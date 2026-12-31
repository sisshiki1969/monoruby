//!
//! objspace's heap dumps: `ObjectSpace.dump` and `dump_all`.
//!
//! An object is one line of JSON with the keys of CRuby's
//! `objspace_dump.c`, in its order, so that what reads such a file (heapy,
//! …) reads these too. Left out are the keys that say nothing here:
//! `shape_id` (there are no object shapes) and `variation_count`, and of the
//! flags `wb_protected`, `marked`, ….
//!
//! No object is allocated while a dump is made, and no Ruby code runs, so
//! nothing is collected on the way and the addresses in it are of one
//! moment.
//!

use super::*;
use crate::alloc::GCBox;
use std::io::Write as _;
use std::ptr::NonNull;

pub(super) fn init(globals: &mut Globals, object_space: ClassId) {
    globals.define_builtin(
        object_space,
        builtin_sig("__dump", DUMP_SIG).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__dump_all", DUMP_ALL_SIG).module_function(),
    );
}

/// How much of a dump is gathered before it is written to a file.
const CHUNK: usize = 1 << 16;

struct Dumper<'a> {
    globals: &'a Globals,
    types: HeapTypes,
    out: Vec<u8>,
}

///
/// Internal: the text of `ObjectSpace.dump(obj)`.
///
#[monoruby_builtin]
fn dump(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    let mut dumper = Dumper::new(globals);
    dumper.value(obj);
    Ok(Value::string_from_vec(dumper.out))
}

///
/// Internal: `ObjectSpace.dump_all`. The text is written to the file
/// descriptor *fd* as it is made, or returned when *fd* is nil. With *full*
/// the free cells have lines too. With *since*, only the objects whose
/// allocation was recorded in that generation or a later one have, and the
/// roots only when it is 0, as in CRuby.
///
#[monoruby_builtin]
fn dump_all(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    full: Value,
    since: Option<Value>,
    fd: Option<Value>,
) -> Result<Value> {
    use std::os::fd::FromRawFd;
    let since = match since {
        Some(v) if !v.is_nil() => Some(v.coerce_to_int_i64(vm, globals)?),
        _ => None,
    };
    let mut file = fd
        .and_then(|fd| fd.try_fixnum())
        // SAFETY: the descriptor of an open IO, which outlives this call and
        // stays its owner: the `File` is never dropped.
        .map(|fd| std::mem::ManuallyDrop::new(unsafe { std::fs::File::from_raw_fd(fd as i32) }));
    let roots = match since {
        None | Some(0) => Some(crate::executor::root_references(globals, vm)),
        Some(_) => None,
    };
    let mut cells: Vec<NonNull<RValue>> = vec![];
    crate::alloc::ALLOC.with(|alloc| {
        alloc.borrow_mut().for_each_cell(|rv| {
            if full.as_bool() || rv.is_alive() {
                cells.push(NonNull::from(rv));
            }
        });
        if let Some(since) = since {
            let alloc = alloc.borrow();
            cells.retain(|cell| {
                alloc
                    .trace
                    .as_ref()
                    .and_then(|trace| trace.get(cell.as_ptr() as usize))
                    .is_some_and(|site| site.generation() as i64 >= since)
            });
        }
    });
    let mut dumper = Dumper::new(globals);
    for (name, references) in roots.into_iter().flatten() {
        dumper.root(name, &references);
    }
    for cell in cells {
        // SAFETY: a registered process string or arena cell from the walk above.
        // Nothing has been collected or allocated since.
        dumper.cell(unsafe { cell.as_ref() });
        if let Some(file) = &mut file
            && dumper.out.len() >= CHUNK
        {
            write_out(globals, file, &mut dumper.out)?;
        }
    }
    match &mut file {
        Some(file) => {
            write_out(globals, file, &mut dumper.out)?;
            Ok(Value::nil())
        }
        None => Ok(Value::string_from_vec(dumper.out)),
    }
}

fn write_out(globals: &Globals, file: &mut std::fs::File, out: &mut Vec<u8>) -> Result<()> {
    file.write_all(out)
        .map_err(|err| MonorubyErr::errno_plain(&globals.store, &err))?;
    out.clear();
    Ok(())
}

impl<'a> Dumper<'a> {
    fn new(globals: &'a Globals) -> Self {
        Self {
            globals,
            types: HeapTypes::new(&globals.store),
            out: vec![],
        }
    }

    fn put(&mut self, s: &str) {
        self.out.extend_from_slice(s.as_bytes());
    }

    fn number(&mut self, key: &str, n: impl std::fmt::Display) {
        // Writing to a Vec does not fail.
        let _ = write!(self.out, ", \"{key}\":{n}");
    }

    fn flag(&mut self, key: &str, on: bool) {
        if on {
            self.number(key, true);
        }
    }

    fn text(&mut self, key: &str, bytes: &[u8]) {
        let _ = write!(self.out, ", \"{key}\":");
        self.quoted(bytes);
    }

    fn address(&mut self, key: &str, v: Value) {
        let _ = write!(self.out, ", \"{key}\":\"{:#x}\"", v.id());
    }

    fn quoted(&mut self, bytes: &[u8]) {
        self.out.push(b'"');
        for &b in bytes {
            match b {
                b'"' => self.put("\\\""),
                b'\\' => self.put("\\\\"),
                0x08 => self.put("\\b"),
                0x0c => self.put("\\f"),
                b'\n' => self.put("\\n"),
                b'\r' => self.put("\\r"),
                b'\t' => self.put("\\t"),
                0..0x20 | 0x7f => {
                    let _ = write!(self.out, "\\u{b:04x}");
                }
                _ => self.out.push(b),
            }
        }
        self.out.push(b'"');
    }

    fn references(&mut self, references: &[NonNull<RValue>]) {
        if references.is_empty() {
            return;
        }
        self.put(", \"references\":[");
        for (i, ptr) in references.iter().enumerate() {
            let sep = if i == 0 { "" } else { ", " };
            let _ = write!(self.out, "{sep}\"{:#x}\"", ptr.as_ptr() as usize);
        }
        self.put("]");
    }

    fn root(&mut self, name: &str, references: &[NonNull<RValue>]) {
        self.put("{\"type\":\"ROOT\"");
        self.text("root", name.as_bytes());
        self.references(references);
        self.put("}\n");
    }

    /// The value *obj* itself: an immediate is not a cell of the heap.
    fn value(&mut self, obj: Value) {
        if let Some(rv) = obj.try_rvalue() {
            self.cell(rv);
        } else if let Some(sym) = obj.try_symbol() {
            self.put("{\"type\":\"SYMBOL\"");
            self.text("value", sym.get_name().as_bytes());
            self.put("}");
        } else if let Some(f) = obj.try_float() {
            let s = float_text(f);
            self.put(&s);
        } else if let Some(i) = obj.try_fixnum() {
            let _ = write!(self.out, "{i}");
        } else {
            self.put(if obj.is_nil() {
                "null"
            } else if obj.as_bool() {
                "true"
            } else {
                "false"
            });
        }
    }

    /// The line of a cell.
    fn cell(&mut self, rv: &RValue) {
        let v = Value::from_rvalue_ref(rv);
        let store = &self.globals.store;
        let _ = write!(self.out, "{{\"address\":\"{:#x}\", \"type\":", v.id());
        if !rv.is_alive() {
            self.put("\"NONE\"");
            self.number("slot_size", size_of::<RValue>());
            self.put("}\n");
            return;
        }
        let ty = self.types.of(store, rv);
        self.quoted(&HEAP_TYPE_NAMES[ty as usize].as_bytes()[2..]);
        self.number("slot_size", size_of::<RValue>());
        let class = class_of(store, rv);
        if let Some(class) = class {
            self.address("class", class);
        }
        self.flag("frozen", ty != HeapType::Imemo && v.is_frozen());
        self.contents(v, rv, ty);
        let mut references = references_of(store, rv);
        references.retain(|ptr| class.is_none_or(|class| class.id() != ptr.as_ptr() as u64));
        self.references(&references);
        if let Some(info) = self.globals.alloc_info(rv) {
            if let Some((source, line)) = &info.source {
                self.text("file", crate::globals::display_path(source).as_bytes());
                self.number("line", line);
            }
            if let Some(method) = info.method {
                self.text("method", method.get_name().as_bytes());
            }
            self.number("generation", info.generation);
        }
        self.number("memsize", self.globals.memsize_of(v));
        let _ = write!(self.out, ", \"flags\":{{\"age\":{}", rv.gc_age());
        self.flag("old", crate::alloc::ALLOC.with(|a| a.borrow().is_old(rv)));
        if let Some(id) = self.globals.issued_object_id(rv) {
            self.number("object_id", id);
        }
        self.put("}}\n");
    }

    /// What the lines of a type have of their own.
    fn contents(&mut self, v: Value, rv: &RValue, ty: HeapType) {
        let store = &self.globals.store;
        match ty {
            HeapType::Imemo => self.text("imemo_type", b"env"),
            HeapType::String => {
                let s = v.as_rstring_inner();
                let shared = s.is_shared();
                self.flag("embedded", !shared && !s.owned_spilled());
                self.flag("chilled", rv.is_chilled());
                if shared {
                    self.flag("shared", true);
                } else {
                    self.number("bytesize", s.as_bytes().len());
                    if s.owned_spilled() {
                        self.number("capacity", s.owned_capacity());
                    }
                    if !s.as_bytes().is_empty() && s.is_ascii_only() {
                        self.text("value", s.as_bytes());
                    }
                }
                if s.encoding() != Encoding::Ascii8 {
                    self.text("encoding", s.encoding().name().as_bytes());
                }
                match s.code_range() {
                    CodeRange::SevenBit => self.text("coderange", b"7bit"),
                    CodeRange::Valid => self.text("coderange", b"valid"),
                    CodeRange::Broken => {
                        self.text("coderange", b"broken");
                        self.flag("broken", true);
                    }
                    CodeRange::Unknown => self.text("coderange", b"unknown"),
                }
            }
            HeapType::Array => {
                let ary = v.as_array_inner();
                self.number("length", ary.len());
                self.flag("shared", ary.is_shared());
                self.flag("embedded", !ary.is_shared() && !ary.owned_spilled());
            }
            HeapType::Hash => {
                let hash = v.as_hash();
                self.number("size", hash.len());
                if let Some(default) = hash.defalut_proc() {
                    self.address("default", default.as_val());
                }
            }
            HeapType::Object => {
                self.flag("embedded", !rv.has_var_table());
                self.number("ivars", rv.get_ivars(store).len());
            }
            HeapType::Class | HeapType::Module | HeapType::IClass => {
                let module = v.as_class();
                if let Some(superclass) = module.superclass_value() {
                    self.address("superclass", superclass);
                }
                if module.is_iclass() {
                    return;
                }
                if module.is_singleton_like() {
                    let real = module.get_real_class().id();
                    if store[real].get_name().is_some() {
                        self.text("real_class_name", store.get_class_name(real).as_bytes());
                    }
                    self.flag("singleton", true);
                } else if store[module.id()].get_name().is_some() {
                    self.text("name", store.get_class_name(module.id()).as_bytes());
                }
            }
            HeapType::Float => {
                if let Some(f) = v.try_float() {
                    self.text("value", float_text(f).as_bytes());
                }
            }
            HeapType::File => {
                if let Ok(fd) = v.as_io_inner().fileno() {
                    self.number("fd", fd);
                }
            }
            HeapType::Data => {
                // The names CRuby gives its C structs where the class has
                // another one.
                let name: std::borrow::Cow<str> = match rv.ty() {
                    ObjTy::PROC => "proc".into(),
                    ObjTy::METHOD | ObjTy::UMETHOD => "method".into(),
                    ObjTy::BINDING => "binding".into(),
                    ObjTy::ENUMERATOR => "enumerator".into(),
                    ObjTy::FIBER => "fiber".into(),
                    ObjTy::THREAD => "VM/thread".into(),
                    ObjTy::TIME => "time".into(),
                    ObjTy::HASH => "set".into(),
                    _ => store.get_class_name(v.real_class(store).id()).into(),
                };
                self.text("struct", name.as_bytes());
            }
            HeapType::Struct
            | HeapType::Regexp
            | HeapType::Bignum
            | HeapType::Match
            | HeapType::Complex
            | HeapType::Rational => {}
        }
    }
}

/// A Float as C's `%#g` prints it, with CRuby's names for the numbers that
/// are none.
fn float_text(f: f64) -> String {
    if f.is_nan() {
        return "NaN".to_string();
    }
    if f.is_infinite() {
        return if f > 0.0 { "Inf" } else { "-Inf" }.to_string();
    }
    let mut buf = [0u8; 32];
    // SAFETY: the buffer's own length bounds what is written, and six
    // digits with a sign and an exponent fit in it.
    let len = unsafe { libc::snprintf(buf.as_mut_ptr().cast(), buf.len(), c"%#g".as_ptr(), f) };
    String::from_utf8_lossy(&buf[..len as usize]).into_owned()
}
