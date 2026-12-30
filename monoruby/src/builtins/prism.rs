use super::*;
use std::ffi::c_char;

//
// Prism: the Ruby-level `Prism` module's native half.
//
// monoruby already links libprism (the `ruby-prism-sys` crate, static) for
// its own parser. The prism gem's Ruby half (`prism.rb`, the node classes,
// `Prism::Serialize`, the `Translation::*` layers) is pure Ruby and ships
// with the vendored stdlib; what it needs from a native backend is one
// call per operation that parses and hands back the *serialized* tree,
// which `Prism::Serialize` turns into node objects. That is exactly what
// the gem's FFI backend (`prism/ffi.rb`) does through the ffi gem; these
// builtins do the same through the library we already carry, and
// `gem/prism/prism.rb` (standing in for the gem's C extension
// `prism/prism.so`) builds the public API on them.
//
// The serialization format is tied to the prism version: the crate and
// the vendored gem must agree (both 2.3.0 today; `Prism::VERSION` is
// read from the library so a mismatch shows up as a version rather than
// as garbage). The C signatures are declared here rather than taken from
// the crate's bindings, which allowlist only what the Rust parser uses.
//

/// `pm_buffer_t` (include/prism/buffer.h): opaque since prism 2.0; only
/// ever handled through a pointer from `pm_buffer_new`.
#[repr(C)]
struct PmBuffer {
    _private: [u8; 0],
}

unsafe extern "C" {
    fn pm_version() -> *const c_char;
    fn pm_ast_version() -> u32;
    fn pm_buffer_new() -> *mut PmBuffer;
    fn pm_buffer_value(buffer: *const PmBuffer) -> *const c_char;
    fn pm_buffer_length(buffer: *const PmBuffer) -> usize;
    fn pm_buffer_free(buffer: *mut PmBuffer);
    fn pm_serialize_parse(buffer: *mut PmBuffer, source: *const u8, size: usize, data: *const c_char);
    fn pm_serialize_parse_comments(
        buffer: *mut PmBuffer,
        source: *const u8,
        size: usize,
        data: *const c_char,
    );
    fn pm_serialize_lex(buffer: *mut PmBuffer, source: *const u8, size: usize, data: *const c_char);
    fn pm_serialize_parse_lex(
        buffer: *mut PmBuffer,
        source: *const u8,
        size: usize,
        data: *const c_char,
    );
    fn pm_serialize_parse_success_p(source: *const u8, size: usize, data: *const c_char) -> bool;
}

/// The head of every `pm_*_node_t` (`pm_node_t`, include/prism/ast.h):
/// all that [`node_id_at`] reads of a node.
#[repr(C)]
struct PmNode {
    type_: u16,
    flags: u16,
    node_id: u32,
    start: u32,
    length: u32,
}

/// `pm_arena_t` / `pm_parser_t`: opaque, handled through pointers.
#[repr(C)]
struct PmOpaque {
    _private: [u8; 0],
}

/// `pm_visit_result_t` (include/prism/node.h).
const PM_VISIT_DESCEND: std::ffi::c_uint = 1;
const PM_VISIT_STOP: std::ffi::c_uint = 2;

unsafe extern "C" {
    fn pm_arena_new() -> *mut PmOpaque;
    fn pm_arena_free(arena: *mut PmOpaque);
    fn pm_parser_new(
        arena: *mut PmOpaque,
        source: *const u8,
        size: usize,
        options: *const std::ffi::c_void,
    ) -> *mut PmOpaque;
    fn pm_parser_free(parser: *mut PmOpaque);
    fn pm_parse(parser: *mut PmOpaque) -> *mut PmNode;
    fn pm_visit_node(
        node: *const PmNode,
        visitor: extern "C" fn(*const PmNode, *mut std::ffi::c_void) -> std::ffi::c_uint,
        data: *mut std::ffi::c_void,
    ) -> bool;
}

/// `pm_node_type` of the nodes error_highlight knows how to spot
/// (`ErrorHighlight::Spotter#spot`'s prism half).
const SPOTTED_NODES: [u16; 10] = [
    14, // PM_BLOCK_NODE
    19, // PM_CALL_NODE
    20, // PM_CALL_OPERATOR_WRITE_NODE
    37, // PM_CONSTANT_PATH_NODE
    38, // PM_CONSTANT_PATH_OPERATOR_WRITE_NODE
    42, // PM_CONSTANT_READ_NODE
    45, // PM_DEF_NODE
    74, // PM_INDEX_OPERATOR_WRITE_NODE
    93, // PM_LAMBDA_NODE
    95, // PM_LOCAL_VARIABLE_OPERATOR_WRITE_NODE
];

/// Nodes that only group other nodes, and so share the extent of what
/// they hold without being what an instruction was compiled from.
const GROUPING_NODES: [u16; 4] = [
    5,   // PM_ARGUMENTS_NODE
    117, // PM_PARENTHESES_NODE
    122, // PM_PROGRAM_NODE
    141, // PM_STATEMENTS_NODE
];

const PM_CONSTANT_PATH_NODE: u16 = 37;
const PM_CONSTANT_PATH_OPERATOR_WRITE_NODE: u16 = 38;
const PM_CONSTANT_READ_NODE: u16 = 42;

struct NodeSearch {
    loc: crate::ast::Loc,
    spotted: Option<u32>,
    other: Option<u32>,
    /// The innermost `Foo::Bar += 1` entered so far: where it starts,
    /// and its id.
    op_cdecl: Option<(u32, u32)>,
}

extern "C" fn node_search_visit(
    node: *const PmNode,
    data: *mut std::ffi::c_void,
) -> std::ffi::c_uint {
    // SAFETY: prism hands the callback a node of the tree being walked
    // and the `NodeSearch` `node_id_at` passed to `pm_visit_node`.
    let (node, search) = unsafe { (&*node, &mut *(data as *mut NodeSearch)) };
    let start = node.start as usize;
    // The same rule as `location_to_loc` in parser/prism_backend.rs.
    let last = (start + node.length as usize).saturating_sub(1).max(start);
    if node.type_ == PM_CONSTANT_PATH_OPERATOR_WRITE_NODE {
        search.op_cdecl = Some((node.start, node.node_id));
    }
    if start == search.loc.0 && last == search.loc.1 {
        if SPOTTED_NODES.contains(&node.type_) {
            // The constant path `Foo::Bar += 1` reads, and each scope
            // of it, is compiled by CRuby as part of the assignment:
            // a NameError there carries the assignment's id. Those
            // nodes all start where the assignment does, and nothing
            // else under it or after it starts there.
            let id = match search.op_cdecl {
                Some((at, id))
                    if at == node.start
                        && matches!(node.type_, PM_CONSTANT_PATH_NODE | PM_CONSTANT_READ_NODE) =>
                {
                    id
                }
                _ => node.node_id,
            };
            search.spotted = Some(id);
            return PM_VISIT_STOP;
        }
        if search.other.is_none() && !GROUPING_NODES.contains(&node.type_) {
            search.other = Some(node.node_id);
        }
    }
    PM_VISIT_DESCEND
}

/// The `node_id` of the node of `source` that covers exactly `loc`,
/// with `source` parsed as `Prism.parse_file` parses it (no options), so
/// that the id names the same node in the tree that call builds.
///
/// monoruby keeps, for each instruction, the extent of the node it was
/// compiled from (a `Loc`), where CRuby keeps that node's id; this turns
/// the one into the other for
/// `RubyVM::AbstractSyntaxTree.node_id_for_backtrace_location`. Several
/// nodes can cover one extent (`foo` is a `CallNode` inside a
/// `StatementsNode`): a node error_highlight can spot wins, then any
/// node that is not a mere grouping.
pub(crate) fn node_id_at(source: &[u8], loc: crate::ast::Loc) -> Option<u32> {
    let mut search = NodeSearch {
        loc,
        spotted: None,
        other: None,
        op_cdecl: None,
    };
    // SAFETY: the arena and the parser are created here and freed below;
    // `source` outlives the parser, which only reads it. The tree lives
    // in the arena, so it is walked before either is freed.
    unsafe {
        let arena = pm_arena_new();
        let parser = pm_parser_new(arena, source.as_ptr(), source.len(), std::ptr::null());
        // Both the parse and the C visitor recurse over nested parameters.
        crate::parser::with_prism_stack(source.len(), || {
            let root = pm_parse(parser);
            if !root.is_null() {
                pm_visit_node(
                    root,
                    node_search_visit,
                    &mut search as *mut NodeSearch as *mut _,
                );
            }
        });
        pm_parser_free(parser);
        pm_arena_free(arena);
    }
    search.spotted.or(search.other)
}

pub(super) fn init(globals: &mut Globals, kernel: ClassId) {
    globals.define_builtin(
        kernel,
        builtin_sig("__prism_setup", PRISM_SETUP_SIG).class_method(),
    );
}

/// ### Kernel.__prism_setup(prism) -> nil
///
/// Put libprism's serializers and `AST_VERSION` on the module *prism*.
///
/// `Prism` is no constant until `require "prism"`, as in CRuby, where a
/// program asks `defined?(Prism)` whether the library is loaded (#3283):
/// gem/prism/prism.rb, the stand-in of the gem's C extension, opens the
/// module and hands it here.
#[monoruby_builtin]
fn prism_setup(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    prism: Value,
) -> Result<Value> {
    let Some(prism) = prism.is_class_or_module() else {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            prism,
            "Module",
        ));
    };
    let klass = prism.id();
    // SAFETY: pm_ast_version returns libprism's constant AST version.
    let ast_version = unsafe { pm_ast_version() };
    globals.set_constant_by_str(klass, "AST_VERSION", Value::integer(ast_version.into()));
    globals.define_builtin(
        klass,
        builtin_sig("__serialize", SERIALIZE_SIG).module_function(),
    );
    globals.define_builtin(
        klass,
        builtin_sig("__parse_success?", PARSE_SUCCESS_SIG).module_function(),
    );
    globals.define_builtin(
        klass,
        builtin_sig("__string_query", STRING_QUERY_SIG).module_function(),
    );
    globals.define_builtin_module_func(klass, "__version", version, 0);
    Globals::class_version_inc();
    Ok(Value::nil())
}

/// The `data` argument of the serializers is the options blob
/// `Prism.dump_options` packs (`pm_options_read` decodes it with the
/// lengths it carries). An empty blob means "no options": NULL, which
/// `pm_options_read` accepts, rather than a short buffer it would read
/// past.
fn options_ptr(options: &[u8]) -> *const c_char {
    if options.is_empty() {
        std::ptr::null()
    } else {
        options.as_ptr() as *const c_char
    }
}

///
/// ### Prism.__serialize(kind, source, options) -> String
///
/// Run the serializer selected by `kind` (0 parse, 1 lex, 2 parse + lex,
/// 3 comments) over `source` with the packed `options`, answering the
/// serialized bytes (ASCII-8BIT).
///
#[monoruby_builtin]
fn serialize(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    let kind = arg0.expect_integer(&globals.store)?;
    let (source_v, options_v) = (arg1, arg2);
    let source = source_v.expect_bytes(&globals.store)?;
    let options = options_v.expect_bytes(&globals.store)?;
    // SAFETY: `buffer` is initialized by prism and freed below; `source`
    // and `options` outlive the calls, which only read them.
    let bytes = unsafe {
        let buffer = pm_buffer_new();
        if buffer.is_null() {
            return Err(MonorubyErr::runtimeerr("Prism: could not allocate the buffer"));
        }
        let data = options_ptr(options);
        let (ptr, len) = (source.as_ptr(), source.len());
        let known = crate::parser::with_prism_stack(len, || {
            match kind {
                0 => pm_serialize_parse(buffer, ptr, len, data),
                1 => pm_serialize_lex(buffer, ptr, len, data),
                2 => pm_serialize_parse_lex(buffer, ptr, len, data),
                3 => pm_serialize_parse_comments(buffer, ptr, len, data),
                _ => return false,
            }
            true
        });
        if !known {
            pm_buffer_free(buffer);
            return Err(MonorubyErr::argumenterr(format!("unknown serializer {kind}")));
        }
        let bytes = std::slice::from_raw_parts(pm_buffer_value(buffer) as *const u8, pm_buffer_length(buffer)).to_vec();
        pm_buffer_free(buffer);
        bytes
    };
    Ok(Value::bytes(bytes))
}

///
/// ### Prism.__parse_success?(source, options) -> bool
///
#[monoruby_builtin]
fn parse_success(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let (source_v, options_v) = (arg0, arg1);
    let source = source_v.expect_bytes(&globals.store)?;
    let options = options_v.expect_bytes(&globals.store)?;
    // SAFETY: both slices outlive the call, which only reads them.
    let ok = crate::parser::with_prism_stack(source.len(), || unsafe {
        pm_serialize_parse_success_p(source.as_ptr(), source.len(), options_ptr(options))
    });
    Ok(Value::bool(ok))
}

///
/// ### Prism.__string_query(kind, string, encoding_name, version = 3) -> Integer
///
/// -1 for an unusable encoding, 0 false, 1 true.
///
#[monoruby_builtin]
fn string_query(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
    arg3: Option<Value>,
) -> Result<Value> {
    use ruby_prism::{StringQuery, Version};

    let kind = arg0.expect_integer(&globals.store)?;
    let (string_v, encoding_v) = (arg1, arg2);
    let bytes = string_v.expect_bytes(&globals.store)?;
    let encoding = encoding_v.expect_str(&globals.store)?;
    if encoding.contains('\0') {
        return Err(MonorubyErr::argumenterr("encoding name contains a NUL"));
    }
    // Use the same version numbers as Prism.dump_options_version.
    let version = match arg3.map(|v| v.expect_integer(&globals.store)).transpose()? {
        Some(0) => Version::Latest,
        Some(1) => Version::CRuby3_3,
        Some(2) => Version::CRuby3_4,
        Some(3) | None => Version::CRuby4_0,
        Some(4) => Version::CRuby4_1,
        Some(n) => return Err(MonorubyErr::argumenterr(format!("invalid version: {n}"))),
    };
    let query = StringQuery::new(bytes).encoding(encoding).version(version);
    let result = match kind {
        0 => query.is_local(),
        1 => query.is_constant(),
        2 => query.is_method_name(),
        3 => query.is_keyword(),
        _ => return Err(MonorubyErr::argumenterr(format!("unknown query {kind}"))),
    };
    Ok(Value::integer(result.map(i64::from).unwrap_or(-1)))
}

///
/// ### Prism.__version -> String
///
#[monoruby_builtin]
fn version(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // SAFETY: `pm_version` answers a static NUL-terminated string.
    let s = unsafe { std::ffi::CStr::from_ptr(pm_version()) };
    Ok(Value::string_from_str(&s.to_string_lossy()))
}

#[cfg(test)]
mod tests {
    use super::node_id_at;
    use crate::ast::Loc;

    /// `Loc` is a first and a last byte, both inclusive.
    #[test]
    fn node_id_at_finds_the_node_of_an_extent() {
        //           0         1         2
        //           0123456789012345678901234567890
        let src = b"foo.bar\nFoo::Bar += 1\nFoo::Bar\n";
        let call = node_id_at(src, Loc(0, 6)).unwrap();
        let recv = node_id_at(src, Loc(0, 2)).unwrap();
        assert_ne!(call, recv);
        // No node is exactly `oo.b`, or reaches past the end.
        assert_eq!(node_id_at(src, Loc(1, 4)), None);
        assert_eq!(node_id_at(src, Loc(0, 99)), None);

        // `Foo::Bar += 1`: the path it reads, and the scope of that
        // path, answer the assignment's id.
        let write = node_id_at(src, Loc(8, 20)).unwrap();
        assert_eq!(node_id_at(src, Loc(8, 15)), Some(write));
        assert_eq!(node_id_at(src, Loc(8, 10)), Some(write));
        // The value is a node of its own, not one the gem spots.
        let one = node_id_at(src, Loc(20, 20)).unwrap();
        assert_ne!(one, write);

        // A path that is only read keeps its own ids.
        let path = node_id_at(src, Loc(22, 29)).unwrap();
        let scope = node_id_at(src, Loc(22, 24)).unwrap();
        assert_ne!(path, scope);
        assert_ne!(path, write);
        assert_ne!(scope, write);

        // A statement that fills its line is found under the nodes that
        // only group it; a source that is nothing but grouping has none.
        assert_eq!(
            node_id_at(b"foo\n", Loc(0, 2)),
            node_id_at(b"foo", Loc(0, 2))
        );
        assert!(node_id_at(b"foo", Loc(0, 2)).is_some());
        assert_eq!(node_id_at(b"", Loc(0, 0)), None);
    }
}
