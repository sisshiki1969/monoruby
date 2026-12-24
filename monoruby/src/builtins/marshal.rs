use super::*;
use num::BigInt;

//
// Marshal module
//

pub(super) fn init(globals: &mut Globals) {
    let klass = globals.define_toplevel_module("Marshal").id();
    // CRuby: Marshal.dump(obj, port=nil, level=-1).
    //  - 1 arg : returns the serialized bytes as a String.
    //  - 2 args: 2nd arg is either an IO-like writer (the bytes are
    //            written to it and the writer is returned) OR an
    //            Integer recursion-depth limit.
    //  - 3 args: obj + io + limit.
    // The recursion limit is accepted for API parity but not enforced
    // (cyclic structures are resolved through the object link table).
    globals.define_builtin(klass, builtin_sig("dump", DUMP_SIG).module_function());
    // CRuby: Marshal.load(source, proc=nil). The optional proc is
    // called once per loaded value during traversal; ignored here
    // because the spec set that depends on the arity passes nil
    // anyway, and surfacing a more useful error later is safer than
    // an arity refusal up front.
    // CRuby: Marshal.load(source, proc = nil, freeze: false). With
    // `freeze: true`, every reconstructed object (except classes and
    // modules) is frozen in place, deeply.
    let load_fid = globals.define_builtin(klass, builtin_sig("load", LOAD_SIG).module_function());
    // `Marshal.restore` is a true alias of `Marshal.load` (same FuncId),
    // so `Marshal.method(:restore) == Marshal.method(:load)`.
    globals.define_builtin_module_func_alias(klass, "restore", load_fid);
}

/// ### Marshal.dump
/// - dump(obj) -> String
/// - dump(obj, port) -> port (port responds to #write)
/// - dump(obj, level) -> String
/// - dump(obj, port, level) -> port
///
/// [https://docs.ruby-lang.org/ja/latest/method/Marshal/m/dump.html]
#[monoruby_builtin]
fn dump(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    // Classify args 1 and 2 into (port, _level). A two-arg call with
    // an Integer second arg is the "(obj, level)" form, NOT a port.
    let (port, level) = match (arg1, arg2) {
        (None, _) => (None, None),
        (Some(a), None) => {
            if a.is_kind_of(&globals.store, INTEGER_CLASS) {
                (None, Some(a))
            } else {
                (Some(a), None)
            }
        }
        (Some(a), Some(b)) => (Some(a), Some(b)),
    };
    // The depth limit: unlimited (`-1`) unless one was given. It is
    // checked per object, so `Marshal.dump([], 0)` raises straight away.
    let level = match level {
        Some(v) => v.coerce_to_i64(&globals.store)? as i32,
        None => -1,
    };
    let mut buf: Vec<u8> = Vec::new();
    // Marshal version header
    buf.push(0x04);
    buf.push(0x08);
    let mut symbols: Vec<IdentId> = Vec::new();
    // Object link table: every non-immediate object written takes a slot
    // in dump order; a repeated reference is emitted as a back-reference.
    // It is rooted for the whole walk (see `DumpLinks`), and an object
    // with what is still to write of it while it is written (see
    // `marshal_dump_value`).
    vm.with_temp_scope(|vm| {
        let mut objects = DumpLinks::new(vm);
        marshal_dump_value(
            &mut buf,
            obj,
            vm,
            globals,
            &mut symbols,
            &mut objects,
            level,
        )
        .map_err(|err| *err)
    })?;
    match port {
        None => Ok(Value::bytes(buf)),
        Some(port) => {
            // CRuby: raises TypeError "instance of IO needed" via the
            // duck-type check `port.respond_to?(:write)`. Drive the
            // standard `respond_to?` dispatch instead of touching
            // method-table internals so a user-defined responder still
            // works.
            let write_id = IdentId::get_id("write");
            let respond_to = IdentId::get_id("respond_to?");
            let responds = match vm.invoke_method_inner(
                globals,
                respond_to,
                port,
                &[Value::symbol(write_id)],
                None,
                None,
            ) {
                Ok(v) => v.as_bool(),
                Err(_) => false,
            };
            if !responds {
                return Err(MonorubyErr::typeerr("instance of IO needed"));
            }
            // CRuby puts the port into binary mode first, when it has a
            // `#binmode` to put it into.
            let binmode = IdentId::get_id("binmode");
            if let Ok(v) = vm.invoke_method_inner(
                globals,
                respond_to,
                port,
                &[Value::symbol(binmode)],
                None,
                None,
            ) && v.as_bool()
            {
                vm.invoke_method_inner(globals, binmode, port, &[], None, None)?;
            }
            let bytes = Value::bytes(buf);
            vm.invoke_method_inner(globals, write_id, port, &[bytes], None, None)?;
            Ok(port)
        }
    }
}

/// ### Marshal.load
/// - load(source) -> Object
/// - load(source, proc) -> Object (proc's return value replaces the loaded object)
///
/// [https://docs.ruby-lang.org/ja/latest/method/Marshal/m/load.html]
#[monoruby_builtin]
fn load(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    source: Value,
    arg1: Option<Value>,
    #[kw(freeze)] freeze_: Option<Value>,
) -> Result<Value> {
    // CRuby takes either a String of bytes or a reader: anything with
    // both `#getbyte` and `#read`, which it first puts into binary mode.
    // It reads the reader lazily, byte by byte; this drains it in one
    // `#read` instead, so a stream carrying more than the one dump is
    // consumed whole.
    let (data, from_io) = match marshal_source_bytes(vm, globals, source)? {
        Some(bytes) => (bytes, false),
        None => (marshal_read_port(vm, globals, source)?, true),
    };
    if data.len() < 2 {
        // A truncated *stream* ran out of bytes; a truncated String is
        // simply bad data. CRuby distinguishes the two.
        return Err(if from_io {
            MonorubyErr::eoferr(&globals.store, "end of file reached")
        } else {
            MonorubyErr::argumenterr("marshal data too short")
        });
    }
    if data[0] != 0x04 || data[1] != 0x08 {
        return Err(MonorubyErr::typeerr(format!(
            "incompatible marshal file format (can't be read)\n\
             \tformat version {}.{} required; {}.{} given",
            4, 8, data[0], data[1]
        )));
    }
    // `freeze:` keyword (positional slot after the optional proc).
    let freeze = freeze_.is_some_and(|v| v.as_bool());
    // CRuby's Marshal.load(src, proc): the proc is called with *each*
    // reconstructed value as it is read (children before their parent),
    // and its return value replaces that value in the parent. Threaded
    // through the reader so every sub-object is visited.
    let proc = arg1.and_then(|v| v.is_proc());
    let mut cursor = MarshalReader::new(&data[2..]);
    cursor.freeze = freeze;
    cursor.proc = proc;
    // Root the reader's object link table for the whole load: it is the
    // only reference to most partially-reconstructed values while
    // `_load` / `marshal_load` / the load proc run Ruby. What the load
    // holds that takes no slot of it is pushed in this scope too (see
    // `MarshalReader::hold`).
    let objects = cursor.objects;
    vm.with_temp_scope(|vm| {
        vm.temp_push(objects.into());
        cursor.read_value(vm, globals).map_err(|err| *err)
    })
}

/// The bytes of a `Marshal.load` source given as a String (`#to_str` is
/// honoured, as CRuby's `rb_check_string_type` does), or `None` when it
/// is not string-like and must be read as a stream.
fn marshal_source_bytes(
    vm: &mut Executor,
    globals: &mut Globals,
    source: Value,
) -> Result<Option<Vec<u8>>> {
    if let Some(s) = source.is_rstring_inner() {
        return Ok(Some(s.as_bytes().to_vec()));
    }
    if let Some(v) = crate::coerce::check_funcall(vm, globals, source, IdentId::TO_STR)? {
        if let Some(s) = v.is_rstring_inner() {
            return Ok(Some(s.as_bytes().to_vec()));
        }
    }
    Ok(None)
}

/// Drain a `Marshal.load` source that is a reader rather than a String.
/// CRuby requires both `#getbyte` and `#read`, and calls `#binmode`
/// first when there is one.
fn marshal_read_port(vm: &mut Executor, globals: &mut Globals, port: Value) -> Result<Vec<u8>> {
    let respond_to = IdentId::get_id("respond_to?");
    let responds = |vm: &mut Executor, globals: &mut Globals, name: &str| -> bool {
        let sym = Value::symbol(IdentId::get_id(name));
        matches!(
            vm.invoke_method_inner(globals, respond_to, port, &[sym], None, None),
            Ok(v) if v.as_bool()
        )
    };
    if !responds(vm, globals, "getbyte") || !responds(vm, globals, "read") {
        return Err(MonorubyErr::typeerr("instance of IO needed"));
    }
    if responds(vm, globals, "binmode") {
        vm.invoke_method_inner(globals, IdentId::get_id("binmode"), port, &[], None, None)?;
    }
    let v = vm.invoke_method_inner(globals, IdentId::get_id("read"), port, &[], None, None)?;
    Ok(match v.is_rstring_inner() {
        Some(s) => s.as_bytes().to_vec(),
        // `#read` at EOF answers nil (or an empty String).
        None => vec![],
    })
}

// ============================================================
// Marshal reader (deserializer)
// ============================================================

/// A dumped `Integer` as a `BigInt`, whichever width it arrived in.
fn marshal_integer_value(v: Value) -> Option<num::BigInt> {
    match v.unpack() {
        RV::Fixnum(i) => Some(num::BigInt::from(i)),
        RV::BigInt(b) => Some(b.clone()),
        _ => None,
    }
}

/// The nanoseconds a `Time` dump's `:submicro` field states.
///
/// Ruby 1.9.1 and older recorded the sub-microsecond part only this
/// way — up to three decimal digits packed two to a byte, most
/// significant first — and CRuby still falls back to it when the
/// `:nano_num` / `:nano_den` pair that replaced it is absent. A nibble
/// that is not a decimal digit ends the number, as CRuby's reader does,
/// so a truncated or padded field reads as far as it is well formed.
fn marshal_submicro_nanos(v: Value) -> u32 {
    let Some(s) = v.is_rstring_inner() else {
        return 0;
    };
    let bytes = s.as_bytes();
    let mut nsec = 0;
    // The high nibble of the first byte, then its low nibble, then the
    // high nibble of the second — hundreds, tens and units.
    for (index, high, weight) in [(0usize, true, 100u32), (0, false, 10), (1, true, 1)] {
        let Some(byte) = bytes.get(index) else { break };
        let digit = if high { byte >> 4 } else { byte & 0xf };
        if digit >= 10 {
            break;
        }
        nsec += digit as u32 * weight;
    }
    nsec
}

/// What the functions of the dumper answer. The error is boxed: a
/// `MonorubyErr` is some two hundred bytes, and a `Result` of one is
/// returned through a slot in the caller's frame, which the functions
/// that recurse once per nesting level of the data would pay at every
/// level (#2865). This one comes back in a register.
type DumpResult<T = ()> = std::result::Result<T, Box<MonorubyErr>>;

/// The same for the reader.
type LoadResult<T> = std::result::Result<T, Box<MonorubyErr>>;

#[cold]
#[inline(never)]
fn boxed_type_err(msg: impl ToString) -> Box<MonorubyErr> {
    Box::new(MonorubyErr::typeerr(msg))
}

/// A byte that starts no value.
#[cold]
#[inline(never)]
fn bad_type_byte(tag: u8) -> Box<MonorubyErr> {
    boxed_arg_err(format!("dump format error(0x{tag:x})"))
}

/// An index into the symbol table that names no symbol.
#[cold]
#[inline(never)]
fn bad_symbol_link() -> Box<MonorubyErr> {
    boxed_arg_err("bad symbol")
}

/// `rb_obj_alloc` of a class that has no allocator.
#[cold]
#[inline(never)]
fn no_allocator_err(globals: &Globals, class_id: ClassId) -> Box<MonorubyErr> {
    let name = globals.store.get_class_name(class_id);
    boxed_type_err(format!("allocator undefined for {name}"))
}

/// A member of an `S` is not the one its class declares there.
#[cold]
#[inline(never)]
fn struct_member_mismatch(class: IdentId, read: IdentId, declared: IdentId) -> Box<MonorubyErr> {
    boxed_type_err(format!(
        "struct {} not compatible (:{} for :{})",
        class.get_name(),
        read.get_name(),
        declared.get_name(),
    ))
}

#[cold]
#[inline(never)]
fn boxed_arg_err(msg: impl ToString) -> Box<MonorubyErr> {
    Box::new(MonorubyErr::argumenterr(msg))
}

/// `Marshal.dump(obj, limit)` ran out of levels.
#[cold]
#[inline(never)]
fn dump_depth_err() -> Box<MonorubyErr> {
    Box::new(MonorubyErr::argumenterr("exceed depth limit"))
}

/// The machine stack ran out (`machine_stack::check`).
#[cold]
#[inline(never)]
fn boxed_stack_err() -> Box<MonorubyErr> {
    Box::new(MonorubyErr::system_stack_error())
}

/// What `MarshalReader::read_object_head` read of an `o`.
struct ObjectHead {
    /// Its slot in the link table.
    obj_idx: usize,
    ivar_count: usize,
    class_sym: IdentId,
    module: Module,
    /// The instance, still empty.
    obj: Value,
    is_set: bool,
}

/// What `MarshalReader::read_struct_head` read of an `S`.
struct StructHead {
    /// Its slot in the link table.
    obj_idx: usize,
    member_count: usize,
    class_sym: IdentId,
    class_id: ClassId,
    /// The members the class declares.
    members: Array,
    /// The instance, its members still unset.
    instance: Value,
}

struct MarshalReader<'a> {
    data: &'a [u8],
    pos: usize,
    /// Symbol table for back-references (';' tag)
    symbols: Vec<IdentId>,
    /// Object table for back-references ('@' tag). A Ruby Array (not a
    /// Rust Vec) so `load` can root the whole link table on the VM temp
    /// stack: reconstruction re-enters Ruby (`_load`, `marshal_load`,
    /// `set_backtrace`, hash inserts), and every partially-built object
    /// in here must survive those collections.
    objects: Array,
    /// `Marshal.load(.., freeze: true)`: deep-freeze reconstructed values.
    freeze: bool,
    /// `Marshal.load(src, proc)`: called with each reconstructed value.
    proc: Option<Proc>,
    /// Object-table slots holding a value the *user protocol* built
    /// (`'u'` / `'U'`). A `'@'` link normally hands its target to the
    /// load proc again, but CRuby does not do that for these two.
    user_protocol_slots: std::collections::HashSet<usize>,
    /// The slot a `'@'` link just resolved, for that decision.
    last_link_slot: usize,
    /// Set while reading a `'C'` (user-class) payload: the value inside
    /// is about to have its class swapped (and may then take ivars), so
    /// it must be its own object — never one shared out of the frozen
    /// string pool by `freeze: true`.
    no_intern: bool,
    /// Ids of container objects currently being built. A `'@'` link that
    /// resolves to one of these (a self-reference into an in-progress
    /// object) does not fire the load proc, matching CRuby.
    building: std::collections::HashSet<u64>,
    /// Modules named by the `'e'` (TYPE_EXTENDED) wrappers around the
    /// object being read, outermost first (CRuby's `extmod`). They are
    /// constants, so they need no rooting here.
    extmod: Vec<Value>,
    /// The next object read is the target of the `'e'` wrappers in
    /// `extmod` (CRuby passes `extmod` only to that one `r_object0`).
    extmod_armed: bool,
    /// The Hash about to be read is wrapped in `C :Hash`, CRuby's marker
    /// for a compare_by_identity Hash: it compares by identity before its
    /// entries go in, so a String key is stored as the object read (not
    /// as a frozen copy).
    identity_hash_next: bool,
    /// The `c` / `m` about to be read is wrapped in an `I`: its name is
    /// UTF-8 rather than bare bytes.
    class_name_is_utf8: bool,
}

impl<'a> MarshalReader<'a> {
    fn new(data: &'a [u8]) -> Self {
        MarshalReader {
            data,
            pos: 0,
            symbols: Vec::new(),
            objects: Array::new_empty(),
            freeze: false,
            no_intern: false,
            user_protocol_slots: std::collections::HashSet::new(),
            last_link_slot: usize::MAX,
            proc: None,
            building: std::collections::HashSet::new(),
            extmod: Vec::new(),
            extmod_armed: false,
            identity_hash_next: false,
            class_name_is_utf8: false,
        }
    }

    fn read_byte(&mut self) -> LoadResult<u8> {
        if self.pos >= self.data.len() {
            return Err(boxed_arg_err("marshal data too short"));
        }
        let b = self.data[self.pos];
        self.pos += 1;
        Ok(b)
    }

    #[inline]
    fn read_bytes(&mut self, n: usize) -> LoadResult<&'a [u8]> {
        if n > self.data.len() - self.pos {
            return Err(boxed_arg_err("marshal data too short"));
        }
        let slice = &self.data[self.pos..self.pos + n];
        self.pos += n;
        Ok(slice)
    }

    /// Read a Marshal-format integer.
    ///
    /// Encoding (inverse of marshal_write_fixnum):
    /// - 0x00 → 0
    /// - 0x06..0x7f (1..122 after subtracting 5) → positive small int
    /// - 0x80..0xfa (-123..-1 after adding 5) → negative small int
    /// - 0x01..0x04 → positive multi-byte (1..4 LE bytes follow)
    /// - 0xfc..0xff → negative multi-byte (1..4 LE bytes follow, count = -n)
    #[inline]
    fn read_fixnum(&mut self) -> LoadResult<i64> {
        let b = self.read_byte()? as i8;
        if b == 0 {
            return Ok(0);
        }
        if b > 0 {
            if b <= 4 {
                // 1..4 positive bytes follow
                let nbytes = b as usize;
                let bytes = self.read_bytes(nbytes)?;
                let mut result: i64 = 0;
                for i in 0..nbytes {
                    result |= (bytes[i] as i64) << (i * 8);
                }
                Ok(result)
            } else {
                // small positive: b - 5
                Ok(b as i64 - 5)
            }
        } else {
            // b < 0
            if b >= -4 {
                // -1..-4: negative multi-byte
                let nbytes = (-b) as usize;
                let bytes = self.read_bytes(nbytes)?;
                let mut result: i64 = -1;
                for i in 0..nbytes {
                    // Clear byte position and set from data
                    result &= !(0xff << (i * 8));
                    result |= (bytes[i] as i64) << (i * 8);
                }
                Ok(result)
            } else {
                // small negative: b + 5
                Ok(b as i64 + 5)
            }
        }
    }

    /// A byte string: its length and that many bytes (CRuby's `r_bytes`).
    fn read_byte_string(&mut self) -> LoadResult<&'a [u8]> {
        match usize::try_from(self.read_fixnum()?) {
            Ok(len) => self.read_bytes(len),
            Err(_) => Err(boxed_arg_err(
                "negative string size (or size too big)",
            )),
        }
    }

    /// How many elements, pairs, members or digits follow (`r_length`).
    fn read_length(&mut self) -> LoadResult<usize> {
        usize::try_from(self.read_fixnum()?).map_err(|_| boxed_arg_err("negative length"))
    }

    /// How many instance variables follow: none when the count is
    /// negative, which CRuby's loop over them takes without a word.
    fn read_ivar_count(&mut self) -> LoadResult<usize> {
        Ok(self.read_fixnum()?.max(0) as usize)
    }

    /// The capacity to give a container of *len* elements up front: each
    /// takes a byte of the data at least, so a length the data cannot
    /// hold reserves no more than what is left of it.
    fn capacity_for(&self, len: usize) -> usize {
        len.min(self.data.len() - self.pos)
    }

    /// Read a symbol (type ':') and register it in the symbol table.
    #[inline(never)]
    fn read_new_symbol(&mut self) -> LoadResult<IdentId> {
        let bytes = self.read_byte_string()?.to_vec();
        // A plain ':' symbol with only ASCII bytes is a normal identifier;
        // one carrying non-ASCII bytes with no encoding wrapper is binary
        // (ASCII-8BIT), matching CRuby's `loads a binary encoded Symbol`.
        let enc = if bytes.is_ascii() {
            Encoding::UsAscii
        } else {
            Encoding::Ascii8
        };
        let id = intern_symbol_bytes(&bytes, enc);
        self.symbols.push(id);
        Ok(id)
    }

    /// Read a symbol, handling `:` (new symbol), `;` (symbol reference),
    /// and `I:` (a new symbol carrying an encoding ivar, e.g. a non-ASCII
    /// instance-variable name).
    fn read_symbol(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<IdentId> {
        let mut tag = self.read_byte()?;
        let wrapped = tag == b'I';
        while tag == b'I' {
            tag = self.read_byte()?;
        }
        match tag {
            b':' if wrapped => {
                // Encoding-wrapped symbol: reuse the 'I' reader, which
                // interns the symbol and registers its symlink slot.
                self.pos -= 1;
                let v = self.read_ivar_wrapped(vm, globals)?;
                Ok(v.try_symbol().unwrap())
            }
            b':' => self.read_new_symbol(),
            b';' if wrapped => Err(boxed_arg_err(
                "dump format error (symlink with encoding)",
            )),
            b';' => self.read_symbol_index(),
            _ => Err(boxed_arg_err(format!(
                "dump format error for symbol(0x{:x})",
                tag
            ))),
        }
    }

    /// Read and return the next marshalled value.
    fn read_value(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        // One level of this recursion per nesting level of the stream.
        if crate::machine_stack::room() == 0 {
            return Err(boxed_stack_err());
        }
        // A symbol back-reference is never re-visited by the load proc —
        // CRuby fires it only where a symbol is first defined. An object
        // back-reference *is* re-visited, except when it points at
        // something the user protocol built (`'u'` / `'U'`), which CRuby
        // hands to the proc once however many times it occurs.
        let tag = self.data.get(self.pos).copied();
        let is_symlink = tag == Some(b';');
        let is_objlink = tag == Some(b'@');
        let mut value = self.read_value_inner(vm, globals)?;
        // `freeze: true` deep-freezes every reconstructed object except
        // classes and modules (which CRuby leaves mutable). Immediates
        // are already frozen, so skip packed values. Because this runs on
        // every recursive `read_value`, sub-objects are frozen too.
        if self.freeze && !value.is_packed_value() && value.is_class_or_module().is_none() {
            value.set_frozen();
        }
        if self.proc.is_none()
            || is_symlink
            || (is_objlink && self.user_protocol_slots.contains(&self.last_link_slot))
        {
            return Ok(value);
        }
        // Fire the load proc (post-order: this runs after the value — and
        // recursively its children — is built). A self-reference into an
        // object still under construction is skipped, matching CRuby.
        self.fire_proc(vm, globals, value)
    }

    /// Hold *val*, an object the load made or the load proc answered that
    /// takes no slot of the link table, until the load is over: the
    /// caller may keep it in a local across the Ruby the rest of the load
    /// runs (see `fire_proc`, `read_data`). It goes on the temp stack, in
    /// `load`'s scope: the reader opens no scope of its own, and Ruby
    /// cannot reach the temp stack (an Array holding it could be found
    /// through `ObjectSpace.each_object` and emptied). An immediate is
    /// left off: no collection can free it.
    fn hold(vm: &mut Executor, val: Value) {
        if val.try_rvalue().is_some() {
            vm.temp_push(val);
        }
    }

    /// Run the load proc on `value` (if one was given) and return its
    /// replacement, unless `value` is a container still under
    /// construction (a self-reference), which CRuby does not visit.
    #[inline(never)]
    fn fire_proc(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        value: Value,
    ) -> LoadResult<Value> {
        if let Some(proc) = self.proc {
            if !self.building.contains(&value.id()) {
                let result = vm.invoke_proc(globals, &proc, &[value])?;
                // An answer other than the value replaces it, but not in
                // the link table: the caller keeps it in a local (a Hash
                // key while its value is read, an object's ivars until the
                // last one is) across the next calls of the proc. It is
                // held until the load is over, or a collection in one of
                // them would free it. The value itself is held already,
                // by the link table or as an earlier answer, and an
                // immediate needs no holding.
                if result.id() != value.id() {
                    Self::hold(vm, result);
                }
                return Ok(result);
            }
        }
        Ok(value)
    }

    fn read_value_inner(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let tag = self.read_byte()?;
        // Only the object an `'e'` wrapper directly encloses sees its
        // modules; anything nested inside that object does not.
        let extended = std::mem::replace(&mut self.extmod_armed, false);
        match tag {
            b'0' => Ok(Value::nil()),
            b'T' => Ok(Value::bool(true)),
            b'F' => Ok(Value::bool(false)),
            b'i' => self.read_small_integer(),
            b'l' => self.read_bignum(),
            b'f' => self.read_float(),
            b':' => self.read_new_symbol().map(Value::symbol),
            b';' => self.read_symbol_link(),
            b'"' => self.read_raw_string(globals, Encoding::Ascii8),
            b'I' => self.read_ivar_wrapped(vm, globals),
            b'[' => self.read_array(vm, globals),
            b'{' => self.read_hash(vm, globals),
            b'}' => self.read_hash_default(vm, globals),
            b'@' => self.read_object_link(),
            b'o' => self.read_user_object(vm, globals),
            b'u' => self.read_user_marshal(vm, globals),
            // 'U' (TYPE_USRMARSHAL): an object whose class defines
            // `marshal_load`. Format: symbol(class) + inner value.
            // On load, allocate a fresh instance of the class and
            // drive `instance.marshal_load(value)`.
            b'U' => self.read_usr_marshal(vm, globals, extended),
            // 'd' (TYPE_DATA): a wrapped C-data object whose class
            // defines `_load_data`. Format: symbol(class) + inner
            // value. On load, allocate an instance and drive
            // `instance._load_data(value)`.
            b'd' => self.read_data(vm, globals),
            // 'C' (TYPE_USERCLASS) wraps a built-in value in a
            // user-defined subclass (e.g. `class S < String; end`'s
            // instance). Format: symbol + inner value.
            b'C' => self.read_user_class(vm, globals),
            // 'e' (TYPE_EXTENDED) wraps a value that's been extended
            // with a module (`obj.extend(M)`). Format: symbol + inner
            // value (possibly another 'e' for further extensions).
            b'e' => self.read_extended(vm, globals),
            // '/' (TYPE_REGEXP) — `length(varint) + source-bytes +
            // 1-byte options flag` (CRuby option bits: 1=/i, 2=/x,
            // 4=/m, 0x10=FIXEDENCODING, 0x20=NOENCODING).
            b'/' => self.read_regexp(),
            // 'S' (TYPE_STRUCT) — `symbol(class_name) +
            // member_count(varint) + (member_sym + value)*`.
            // The class must already exist (created via
            // `Struct.new("Name", ...)`); CRuby raises TypeError if
            // the declared members don't match the class's actual
            // member list.
            b'S' => self.read_struct(vm, globals),
            // 'c' (TYPE_CLASS) — `length(varint) + name-bytes`.
            // Resolves to the named class. CRuby raises ArgumentError
            // when the constant is missing and TypeError when it
            // resolves to a module instead of a class.
            b'c' => self.read_class_ref(vm, globals),
            // 'm' (TYPE_MODULE) — same shape as 'c' but the constant
            // must resolve to a *module*. (Class ⇒ TypeError.)
            b'm' => self.read_module_ref(vm, globals),
            // 'M' (TYPE_MODULE_OLD) — legacy tag that accepts either
            // a class or a module (Ruby 1.8 wrote this for both).
            b'M' => self.read_class_or_module_ref(vm, globals),
            _ => Err(bad_type_byte(tag)),
        }
    }

    /// `i`: an Integer of up to 31 bits, or of 32 when the data is not
    /// `Marshal.dump`'s.
    #[inline(never)]
    fn read_small_integer(&mut self) -> LoadResult<Value> {
        let n = self.read_fixnum()?;
        Ok(Value::integer(n))
    }

    /// `;`: a Symbol read before, by its index.
    #[inline(never)]
    fn read_symbol_link(&mut self) -> LoadResult<Value> {
        self.read_symbol_index().map(Value::symbol)
    }

    fn read_symbol_index(&mut self) -> LoadResult<IdentId> {
        let idx = self.read_fixnum()? as usize;
        self.symbols.get(idx).copied().ok_or_else(bad_symbol_link)
    }

    /// `@`: an object read before, by its index.
    #[inline(never)]
    fn read_object_link(&mut self) -> LoadResult<Value> {
        let idx = self.read_fixnum()? as usize;
        self.last_link_slot = idx;
        match self.objects.get(idx) {
            Some(val) => Ok(*val),
            None => Err(boxed_arg_err("dump format error (unlinked)")),
        }
    }

    /// Read a Bignum value.
    /// Format: sign_byte('+'/'-') + marshal_int(word_count) + LE 16-bit words
    #[inline(never)]
    fn read_bignum(&mut self) -> LoadResult<Value> {
        let sign_byte = self.read_byte()?;
        let word_count = self.read_length()?;
        let bytes = self.read_bytes(word_count * 2)?;
        let sign = match sign_byte {
            b'+' => num::bigint::Sign::Plus,
            b'-' => num::bigint::Sign::Minus,
            _ => return Err(boxed_arg_err("invalid Bignum sign")),
        };
        let n = BigInt::from_bytes_le(sign, bytes);
        let val = Value::bigint(n);
        self.objects.push(val);
        Ok(val)
    }

    /// Read a Float value.
    /// Format: marshal_int(string_length) + string_bytes
    #[inline(never)]
    fn read_float(&mut self) -> LoadResult<Value> {
        let bytes = self.read_byte_string()?;
        // CRuby's float payload is a NUL-terminated decimal string; any
        // bytes after the first '\0' are a legacy mantissa extension
        // (raw, non-UTF-8) used for exact reconstruction. We parse the
        // textual prefix, which reproduces the value to full precision.
        let text = match bytes.iter().position(|&b| b == 0) {
            Some(nul) => &bytes[..nul],
            None => bytes,
        };
        let f = match text {
            b"inf" => f64::INFINITY,
            b"-inf" => f64::NEG_INFINITY,
            b"nan" => f64::NAN,
            _ => leading_float(text),
        };
        let val = Value::float(f);
        self.objects.push(val);
        Ok(val)
    }

    /// Read a raw string (after the '"' tag has already been consumed).
    /// Format: marshal_int(length) + bytes
    #[inline(never)]
    fn read_raw_string(&mut self, globals: &mut Globals, encoding: Encoding) -> LoadResult<Value> {
        let bytes = self.read_byte_string()?;
        if self.freeze && !self.no_intern {
            // `freeze: true` hands back *interned* Strings, so two equal
            // ones load as the same object (CRuby's
            // `rb_str_to_interned_str`).
            let enc = if encoding.is_utf8_compatible() {
                Encoding::UTF8
            } else {
                encoding
            };
            let bytes = bytes.to_vec();
            let val = globals.store.intern_frozen_str(&bytes, enc);
            self.objects.push(val);
            return Ok(val);
        }
        let val = if encoding.is_utf8_compatible() {
            Value::string_from_inner(RStringInner::from_encoding(bytes, Encoding::UTF8))
        } else {
            // Non-UTF-8 encodings (Ascii8 / dummy): preserve the
            // declared encoding tag verbatim. Marshal data records
            // ASCII-8BIT for `String#b` etc., and round-tripping
            // dummy encodings should be lossless.
            Value::string_from_inner(RStringInner::from_encoding(bytes, encoding))
        };
        self.objects.push(val);
        Ok(val)
    }

    /// Read an instance-variable-wrapped object.
    /// Format: inner_object + marshal_int(ivar_count) + (symbol + value) pairs
    ///
    /// The most common case is a UTF-8 string: I + " + data + 1 + :E + T
    #[inline(never)]
    fn read_ivar_wrapped(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let inner_tag = self.read_byte()?;
        match inner_tag {
            b'"' => {
                // String with instance variables (encoding + optional
                // user ivars).
                let bytes = self.read_byte_string()?.to_vec();
                // The dumper gives the String its link slot *before* it
                // writes the ivars, so an ivar value holding an object
                // takes the next slot, not this one. Reserving the slot
                // here keeps the reader's numbering identical — without
                // it, `Marshal.dump([s, s])` for a String carrying an
                // object ivar loaded back as `[s, that_object]`.
                let idx = self.objects.len();
                self.objects.push(Value::nil());
                let (encoding, user_ivars) = self.read_encoding_ivars(vm, globals)?;
                // Interning is for plain Strings only: one carrying
                // instance variables must stay its own object.
                let val = if self.freeze && !self.no_intern && user_ivars.is_empty() {
                    globals.store.intern_frozen_str(&bytes, encoding)
                } else {
                    Value::string_from_inner(RStringInner::from_encoding(&bytes, encoding))
                };
                self.objects[idx] = val;
                for &(sym, ivar_val) in &user_ivars {
                    globals.set_ivar(val, sym, ivar_val)?;
                }
                globals.store.keep_ivar_order(val, &user_ivars);
                Ok(val)
            }
            b'/' => {
                // Regexp with its encoding ivar (and any user ivars).
                // The source's declared encoding only arrives with those
                // ivars, so the pattern is built once they are read —
                // behind a reserved slot, as for a String.
                let bytes = self.read_byte_string()?.to_vec();
                let opt_byte = self.read_byte()? as u32;
                let idx = self.objects.len();
                self.objects.push(Value::nil());
                let (encoding, user_ivars) = self.read_encoding_ivars(vm, globals)?;
                let val = build_marshal_regexp(&bytes, opt_byte, encoding)?;
                self.objects[idx] = val;
                for &(sym, ivar_val) in &user_ivars {
                    globals.set_ivar(val, sym, ivar_val)?;
                }
                globals.store.keep_ivar_order(val, &user_ivars);
                Ok(val)
            }
            b':' => {
                // Encoding-wrapped new symbol ('I' + ':'): the name bytes
                // are interned under the encoding recorded by the ivar.
                // Reserve the symlink slot before reading the encoding
                // symbol so the two land in the same order they were
                // written.
                let bytes = self.read_byte_string()?.to_vec();
                let idx = self.symbols.len();
                self.symbols.push(IdentId::get_id(""));
                let (encoding, _user_ivars) = self.read_encoding_ivars(vm, globals)?;
                // `r_symreal`: the name is validated under the encoding
                // its ivar records — any but ASCII-8BIT, where every byte
                // is a character. `String#to_sym` can make a US-ASCII
                // Symbol of 8-bit bytes, and that one does not load back
                // (#1987).
                if encoding != Encoding::Ascii8 {
                    let name = RStringInner::from_encoding(&bytes, encoding);
                    if !name.is_valid_encoding() {
                        return Err(boxed_arg_err(format!(
                            "invalid byte sequence in {}: \"{}\"",
                            encoding.name(),
                            name.inspect()
                        )));
                    }
                }
                let id = intern_symbol_bytes(&bytes, encoding);
                self.symbols[idx] = id;
                Ok(Value::symbol(id))
            }
            b'u' => {
                // Encoding-wrapped userdef ('I' + 'u'): the payload string
                // handed to `_load` carries the encoding recorded by the
                // trailing ivar block. For Time the block also carries the
                // `:offset` / `:zone` (and any user) ivars.
                let class_sym = self.read_symbol(vm, globals)?;
                let bytes = self.read_byte_string()?.to_vec();
                let (encoding, user_ivars) = self.read_encoding_ivars(vm, globals)?;
                let result = self.finish_user_marshal(vm, globals, class_sym, &bytes, encoding)?;
                // Apply the extra ivars: `:offset` restores a Time's fixed
                // offset (the payload only recovers the wall clock), `:zone`
                // is informational, everything else is a real user ivar.
                if result.ty() == Some(ObjTy::TIME) {
                    let mut nano_num: Option<num::BigInt> = None;
                    let mut nano_den = num::BigInt::from(1);
                    let mut submicro: Option<Value> = None;
                    for (sym, val) in user_ivars {
                        match sym.get_name().as_str() {
                            "offset" => {
                                crate::builtins::time::time_reinterpret_offset(result, val);
                            }
                            // The dumped zone *name*. The rebuilt time
                            // is at a plain offset (the dump records no
                            // rule to follow), but it reports the name:
                            // CRuby's loaded time answers `#zone` "EDT"
                            // and `#dst?` false alike.
                            "zone" => {
                                if val.is_str().is_some() {
                                    let zone =
                                        crate::builtins::time::time_resolve_marshal_zone(
                                            vm, globals, result, val,
                                        )?;
                                    globals.set_ivar(
                                        result,
                                        IdentId::get_id(crate::builtins::time::ZONE_IVAR),
                                        zone,
                                    )?;
                                }
                            }
                            "nano_num" => {
                                nano_num = marshal_integer_value(val);
                            }
                            "nano_den" => {
                                if let Some(d) = marshal_integer_value(val)
                                    && d != num::BigInt::from(0)
                                {
                                    nano_den = d;
                                }
                            }
                            // The same value again as packed digits,
                            // for readers older than `:nano_num`, and
                            // the only record of it in a dump older
                            // than that pair. It is not a user ivar.
                            "submicro" => submicro = Some(val),
                            _ => {
                                globals.set_ivar(result, sym, val)?;
                            }
                        }
                    }
                    // Restore sub-microsecond precision after any offset
                    // reinterpretation, from whichever of the two fields
                    // the dump carries.
                    let (nano_num, nano_den) = match nano_num {
                        Some(n) => (n, nano_den),
                        None => (
                            num::BigInt::from(
                                submicro.map_or(0, marshal_submicro_nanos),
                            ),
                            num::BigInt::from(1),
                        ),
                    };
                    if nano_num != num::BigInt::from(0) {
                        crate::builtins::time::time_marshal_add_subnano(
                            globals, result, nano_num, nano_den,
                        )?;
                    }
                    crate::builtins::time::time_marshal_settle(globals, result);
                } else {
                    for (sym, val) in user_ivars {
                        globals.set_ivar(result, sym, val)?;
                    }
                }
                Ok(result)
            }
            _ => {
                self.pos -= 1;
                self.class_name_is_utf8 = matches!(inner_tag, b'c' | b'm');
                self.read_ivar_wrapped_object(vm, globals)
            }
        }
    }

    /// Other I-wrapped types: an Array / Hash / object with user
    /// instance variables, or a Regexp carrying its encoding ivar. Read
    /// the payload with the non-freezing inner reader so the ivars can
    /// be applied before the outer `read_value` freezes the whole thing
    /// (under `freeze: true`).
    #[inline(never)]
    fn read_ivar_wrapped_object(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<Value> {
        let val = self.read_value_inner(vm, globals)?;
        let ivar_count = self.read_ivar_count()?;
        let mut set = vec![];
        for _ in 0..ivar_count {
            let sym = self.read_symbol(vm, globals)?;
            let ivar_val = self.read_value(vm, globals)?;
            // `:E` / `:encoding` describe the payload's encoding
            // (already applied when the value was built); every
            // other symbol is a real user instance variable.
            if Self::is_encoding_ivar(sym) {
                continue;
            }
            Self::set_ivar(globals, val, sym, ivar_val)?;
            set.push((sym, ivar_val));
        }
        globals.store.keep_ivar_order(val, &set);
        Ok(val)
    }

    #[inline(never)]
    fn is_encoding_ivar(sym: IdentId) -> bool {
        let name = sym.get_name();
        name == "E" || name == "encoding"
    }

    /// Read an Array.
    /// Format: marshal_int(length) + elements
    #[inline(never)]
    fn read_array(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let len = self.read_length()?;
        // Create the array up-front and register it so a self-reference
        // encountered while reading the elements links back to this very
        // object (CRuby resolves cyclic arrays this way).
        let arr = self.begin_container(Value::array_with_capacity(self.capacity_for(len)));
        let mut array = arr.as_array();
        for _ in 0..len {
            let val = self.read_value(vm, globals)?;
            array.push(val);
        }
        self.end_container(arr);
        Ok(arr)
    }

    /// *val*, an Array or a Hash still to fill, takes its slot of the
    /// link table and is under construction from here on.
    #[inline(never)]
    fn begin_container(&mut self, val: Value) -> Value {
        self.objects.push(val);
        self.building.insert(val.id());
        val
    }

    /// The elements of *val* are read.
    #[inline(never)]
    fn end_container(&mut self, val: Value) {
        self.building.remove(&val.id());
    }

    /// Read a Hash.
    /// Format: marshal_int(length) + (key + value) pairs, and — for the
    /// `'}'` (default-value) tag — a trailing default value.
    fn read_hash(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        self.read_hash_inner(vm, globals, false)
    }

    /// Read a Hash carrying a default value (`'}'` tag).
    fn read_hash_default(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        self.read_hash_inner(vm, globals, true)
    }

    #[inline(never)]
    fn read_hash_inner(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        has_default: bool,
    ) -> LoadResult<Value> {
        let len = self.read_length()?;
        // Create the hash up-front and register it so a self-reference in
        // a key or value links back to this object (cyclic hashes).
        let hash = self.begin_container(Self::new_hash());
        let map = hash.as_hash();
        if std::mem::take(&mut self.identity_hash_next) {
            Self::hash_compare_by_identity(map, vm, globals)?;
        }
        for _ in 0..len {
            let key = self.read_value(vm, globals)?;
            let val = self.read_value(vm, globals)?;
            Self::hash_aset(map, key, val, vm, globals)?;
        }
        self.end_container(hash);
        if has_default {
            let default = self.read_value(vm, globals)?;
            Self::hash_set_default(map, default, vm, globals)?;
        }
        Ok(hash)
    }

    // What `read_hash_inner` and the other readers that recurse call for
    // an operation of the core, out of line: the `Result` of a
    // `MonorubyErr` such an operation answers would otherwise take its
    // two hundred bytes in the frame of every nesting level (see
    // `LoadResult`).

    #[inline(never)]
    fn new_hash() -> Value {
        Value::hash(RubyMap::default())
    }

    #[inline(never)]
    fn hash_compare_by_identity(
        mut map: Hashmap,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<()> {
        Ok(map.compare_by_identity(vm, globals)?)
    }

    #[inline(never)]
    fn hash_aset(
        mut map: Hashmap,
        key: Value,
        val: Value,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<()> {
        Ok(map.aset(key, val, vm, globals)?)
    }

    #[inline(never)]
    fn hash_set_default(
        mut map: Hashmap,
        default: Value,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<()> {
        Ok(map.set_defalut_value(default, vm, globals)?)
    }

    #[inline(never)]
    fn set_ivar(globals: &mut Globals, obj: Value, name: IdentId, val: Value) -> LoadResult<()> {
        Ok(globals.set_ivar(obj, name, val)?)
    }

    /// Read a user-defined object ('o' tag).
    /// Format: symbol(class_name) + marshal_int(ivar_count) + (symbol + value) pairs
    ///
    /// We create a generic object with instance variables stored as a Hash.
    ///
    /// In three steps, of which only this one stays on the machine stack
    /// while the instance variables are read: what precedes them
    /// (`read_object_head`) and what is made of them (`finish_object`)
    /// have the locals, and this frame is paid once per nesting level
    /// of the data.
    #[inline(never)]
    fn read_user_object(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let head = self.read_object_head(vm, globals)?;
        // Read instance variables.
        let mut ivars: Vec<(IdentId, Value)> = Vec::with_capacity(self.capacity_for(head.ivar_count));
        for _ in 0..head.ivar_count {
            let ivar_sym = self.read_symbol(vm, globals)?;
            let val = self.read_value(vm, globals)?;
            ivars.push((ivar_sym, val));
        }
        self.finish_object(vm, globals, &head, ivars)
    }

    /// The class of an `o` and its instance, still empty, in its slot of
    /// the link table.
    #[inline(never)]
    fn read_object_head(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<ObjectHead> {
        let class_sym = self.read_symbol(vm, globals)?;
        // Reserve an object slot
        let obj_idx = self.objects.len();
        self.objects.push(Value::nil());

        // Look up the class, walking a `::`-separated path so nested
        // classes (e.g. `MarshalSpec::Foo`) resolve correctly.
        let module = resolve_class(vm, globals, class_sym)?;
        // A class with an allocator of its own has internal storage (a
        // Range, an Array, …), which a plain `Value::object` would lack:
        // its methods would panic. A Range, a Set or an exception is
        // rebuilt from the instance variables; no dump writes an instance
        // of the others this way.
        match globals.store[module.id()].alloc_func() {
            Some(f) if f as *const () == crate::default_alloc_func as *const () => {}
            None if !cruby_allocates(module) => {
                return Err(no_allocator_err(globals, module.id()));
            }
            _ if class_sym.get_name() == "Range"
                || is_exception_class(globals, module)
                || module_inherits(module, SET_CLASS) => {}
            _ => return Err(boxed_arg_err("dump format error")),
        }
        // A Set arrives as an object whose `@hash` holds its members
        // (see `marshal_dump_set`). The real, still empty, Set is what
        // gets registered, so that a member linking back to the set
        // finds it.
        let is_set = module_inherits(module, SET_CLASS);
        let obj = if is_set {
            super::set::set_alloc_func(module.id(), globals)
        } else {
            Value::object(module.id())
        };
        // Register the (still-empty) instance right away: the rooted
        // link table keeps the fresh object alive across the ivar
        // `read_value`s below, and a self-reference resolves to the
        // instance rather than nil.
        self.objects[obj_idx] = obj;
        let ivar_count = self.read_ivar_count()?;
        Ok(ObjectHead {
            obj_idx,
            ivar_count,
            class_sym,
            module,
            obj,
            is_set,
        })
    }

    /// The object an `o` stands for, from the instance variables read.
    #[inline(never)]
    fn finish_object(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        head: &ObjectHead,
        ivars: Vec<(IdentId, Value)>,
    ) -> LoadResult<Value> {
        let &ObjectHead {
            obj_idx,
            class_sym,
            module,
            obj,
            is_set,
            ..
        } = head;
        let class_name = class_sym.get_name();
        // Built-in classes with internal storage (e.g. Range, Exception)
        // can't be represented as generic 'o' objects; reconstruct the
        // real value from its ivars.
        let built_obj = if class_name == "Range" {
            let mut begin = Value::nil();
            let mut end = Value::nil();
            let mut excl = false;
            for (name, val) in &ivars {
                match name.get_name().as_str() {
                    "begin" => begin = *val,
                    "end" => end = *val,
                    "excl" => excl = val.as_bool(),
                    _ => {}
                }
            }
            Value::range(begin, end, excl)
        } else if is_exception_class(globals, module) {
            // Rebuild an Exception from its `:mesg` / `:bt` ivars, then
            // restore any user ivars and the backtrace.
            let mut mesg: Option<Value> = None;
            let mut backtrace: Option<Value> = None;
            let mut cause: Option<Value> = None;
            let mut user_ivars: Vec<(IdentId, Value)> = Vec::new();
            let mut split_at: Option<usize> = None;
            // CRuby restores the fields as they come: one dumped without
            // `mesg` stays uninitialized, and `receiver` before `key`
            // keeps that order on the next dump (#2013).
            let mut has_mesg = false;
            let mut receiver_first = false;
            let mut seen_key = false;
            for (name, _) in &ivars {
                match name.get_name().as_str() {
                    "key" => seen_key = true,
                    "receiver" if !seen_key => receiver_first = true,
                    "mesg" => has_mesg = true,
                    _ => {}
                }
            }
            for (name, val) in &ivars {
                match name.get_name().as_str() {
                    // The dumped object is the message object, whatever it
                    // is (#2031): a String keeps its bytes and encoding.
                    "mesg" => {
                        if !val.is_nil() {
                            mesg = Some(*val);
                        }
                    }
                    "bt" => {
                        if !val.is_nil() {
                            backtrace = Some(*val);
                        }
                    }
                    // `#cause` lives in the internal `/cause` slot, which
                    // `get_ivars` hides — so it arrives here as the plain
                    // name CRuby dumps and goes back to that slot.
                    "cause" => {
                        if !val.is_nil() {
                            cause = Some(*val);
                        }
                    }
                    // Location objects are CRuby's own; monoruby keeps
                    // the backtrace as strings and has nothing to restore.
                    // `exception_loader` leaves the field nil (it is the
                    // backtrace itself on the wire).
                    // Where it came is kept: an instance variable after it
                    // was set after the raise, and goes after it again on
                    // the next dump (#2013).
                    "bt_locations" => {
                        split_at.get_or_insert(user_ivars.len());
                    }
                    // A field of a builtin exception goes back to the
                    // hidden slot its accessor reads; any other name
                    // without an `@` is kept where nothing but the next
                    // dump sees it.
                    field => match exception_field_slot(&globals.store, module, field) {
                        Some(slot) => user_ivars.push((IdentId::get_id(slot), *val)),
                        None if field.starts_with('@') => user_ivars.push((*name, *val)),
                        None => user_ivars.push((
                            IdentId::get_id(&format!("{EXTRA_FIELD_PREFIX}{field}")),
                            *val,
                        )),
                    },
                }
            }
            let bt_locations_at = split_at.unwrap_or(user_ivars.len());
            user_ivars.insert(
                bt_locations_at,
                (
                    IdentId::get_id(&format!("{EXTRA_FIELD_PREFIX}bt_locations")),
                    Value::nil(),
                ),
            );
            // A nil `:mesg` means "no explicit message"; CRuby's default
            // message is then the class name.
            let mut exc =
                Value::new_exception_from_with_class(class_name.clone(), module.id(), module.id());
            match mesg {
                // The dumped message is the message now, whoever built it.
                Some(mesg) => super::exception::set_mesg(exc.is_exception_mut().unwrap(), mesg),
                // None: the class name, as a fresh exception's.
                None => {
                    let ex = exc.is_exception_mut().unwrap();
                    ex.set_message(String::new());
                    ex.given_message = false;
                    ex.default_message_class = Some(module.id());
                }
            }
            if !has_mesg {
                exc.set_exception_uninitialized();
            }
            if receiver_first && seen_key {
                exc.set_exception_receiver_first();
            }
            if let Some(bt) = backtrace {
                let set_bt = IdentId::get_id("set_backtrace");
                vm.invoke_method_inner(globals, set_bt, exc, &[bt], None, None)?;
            }
            if let Some(cause) = cause {
                globals.set_ivar(exc, IdentId::get_id("/cause"), cause)?;
            }
            for (i, (name, val)) in user_ivars.into_iter().enumerate() {
                if i == bt_locations_at && split_at.is_some() {
                    let slots = globals.store.ivar_slots_present(exc);
                    exc.is_exception_mut().unwrap().ivars_at_raise = Some(slots);
                }
                globals.set_ivar(exc, name, val)?;
            }
            exc
        } else if is_set {
            // CRuby reads the fields into a scratch object and takes
            // `@hash` from it: any other field is dropped, and a missing
            // one is nil, which is not a Hash.
            let hash = ivars
                .iter()
                .rev()
                .find(|(name, _)| name.get_name() == "@hash")
                .map_or(Value::nil(), |(_, val)| *val);
            if hash.ty() != Some(ObjTy::HASH) {
                return Err(MonorubyErr::wrong_argument_type(globals, hash, "Hash").into());
            }
            // The members are already keyed in the Hash just read, so its
            // content is taken over as it is (with its identity mode)
            // rather than inserted a second time.
            if let Some((_, val)) = hash
                .as_hashmap_inner()
                .iter()
                .find(|(_, val)| val.id() != Value::bool(true).id())
            {
                return Err(MonorubyErr::runtimeerr(format!(
                    "expect true as Set value: {}",
                    val.get_real_class_name(&globals.store)
                ))
                .into());
            }
            let mut set = obj.as_hash();
            set.replace_inner(hash.as_hashmap_inner().clone_inner());
            // `@hash` is dumped with CRuby's default of `false`; a Set
            // here has none.
            set.set_defalut_value(Value::nil(), vm, globals)?;
            obj
        } else {
            let has_fields = has_object_fields(&class_name);
            for (name, val) in &ivars {
                // A field dumped under a name without an `@` goes back
                // to the hidden slot its accessor reads.
                let name = if has_fields {
                    let wire = name.get_name();
                    match object_fields(&class_name).find(|(w, _)| *w == wire) {
                        Some((_, slot)) => IdentId::get_id(slot),
                        None => *name,
                    }
                } else {
                    *name
                };
                globals.set_ivar(obj, name, *val)?;
            }
            globals.store.keep_ivar_order(obj, &ivars);
            obj
        };
        self.objects[obj_idx] = built_obj;
        Ok(built_obj)
    }

    /// Read a user-defined object ('u' tag, TYPE_USERDEF).
    /// Format: `symbol(class_name) + length(varint) + raw-bytes`.
    /// On load CRuby calls the class's `_load` *class* method with
    /// the raw bytes as a String and returns the result. (This is
    /// distinct from `'U'` / `TYPE_USRMARSHAL`, which dispatches to
    /// the *instance* method `marshal_load`.)
    ///
    /// Until this fix, monoruby read the symbol and then ran
    /// `read_value` to consume the trailing payload — but `'u'`'s
    /// payload is *not* a nested marshal value; it's a raw byte
    /// string. The misalignment surfaced as bogus
    /// "unsupported marshal type tag: 0xNN ('?')" errors on the
    /// next dispatch because `read_value` reinterpreted the length
    /// byte as a tag.
    #[inline(never)]
    fn read_user_marshal(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let bytes = self.read_byte_string()?.to_vec();
        self.finish_user_marshal(vm, globals, class_sym, &bytes, Encoding::Ascii8)
    }

    /// Resolve the `'u'` payload's class, hand the payload string to its
    /// `_load` class method in the given encoding, and register the
    /// result for `'@'` back-references. Shared by the bare `'u'` reader
    /// and the `'I' 'u'` (encoding-wrapped) path.
    #[inline(never)]
    fn finish_user_marshal(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        class_sym: IdentId,
        bytes: &[u8],
        encoding: Encoding,
    ) -> LoadResult<Value> {
        // The payload string is handed to `_load` in its recorded encoding.
        let payload = || Value::string_from_inner(RStringInner::from_encoding(bytes, encoding));
        let class_name = class_sym.get_name();
        // A NameError's deferred message (CRuby's `NameError::message`,
        // a class no Ruby code can name) loads as the String it was
        // dumped as, which is what its `_load` answers (#2013).
        if class_name == "NameError::message" {
            self.user_protocol_slots.insert(self.objects.len());
            let payload = payload();
            self.objects.push(payload);
            return Ok(payload);
        }
        let module = resolve_class(vm, globals, class_sym)?;
        let load_id = IdentId::get_id("_load");
        if !crate::coerce::obj_respond_to(vm, globals, module.as_val(), load_id)? {
            return Err(boxed_type_err(format!(
                "class {class_name} needs to have method '_load'"
            )));
        }
        let mut result =
            vm.invoke_method_inner(globals, load_id, module.as_val(), &[payload()], None, None)?;
        // `Encoding._load` hands the name back; the encoding it names is
        // looked up here, as CRuby's compat loader does, so an unknown
        // name is the same ArgumentError `Encoding.find` raises.
        if module.id() == super::encoding::encoding_class(globals)
            && let Some(name) = result.is_str()
        {
            result = super::encoding::find_encoding_object(globals, name).ok_or_else(|| {
                boxed_arg_err(format!("unknown encoding name - {}", name))
            })?;
        }
        // Register the reconstructed object so later `'@'` links resolve.
        self.user_protocol_slots.insert(self.objects.len());
        self.objects.push(result);
        Ok(result)
    }

    /// Read an ivar block (`:E T`/`:E F`/`:encoding "name"` plus any user
    /// ivars) following a String/Regexp/userdef payload inside an `'I'`
    /// wrapper. Returns the encoding it denotes and the user ivars (the
    /// non-encoding pairs) so the caller can apply them to the value.
    #[inline(never)]
    fn read_encoding_ivars(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<(Encoding, Vec<(IdentId, Value)>)> {
        let ivar_count = self.read_ivar_count()?;
        let mut encoding = Encoding::Ascii8;
        let mut user_ivars = Vec::new();
        for _ in 0..ivar_count {
            let sym = self.read_symbol(vm, globals)?;
            let sym_name = sym.get_name();
            if sym_name == "E" {
                match self.read_byte()? {
                    b'T' => {
                        encoding = Encoding::UTF8;
                        // CRuby also passes the encoding flag value to the
                        // load proc (its return is irrelevant here).
                        self.fire_proc(vm, globals, Value::bool(true))?;
                    }
                    b'F' => {
                        encoding = Encoding::UsAscii;
                        self.fire_proc(vm, globals, Value::bool(false))?;
                    }
                    _ => {
                        self.pos -= 1;
                        let enc_val = self.read_value(vm, globals)?;
                        if let Some(s) = enc_val.is_rstring_inner() {
                            let enc_name = std::str::from_utf8(s.as_bytes()).unwrap_or("");
                            encoding =
                                Encoding::try_from_str(enc_name).unwrap_or(Encoding::Ascii8);
                        }
                    }
                }
            } else if sym_name == "encoding" {
                let enc_val = self.read_value(vm, globals)?;
                if let Some(s) = enc_val.is_rstring_inner() {
                    let enc_name = std::str::from_utf8(s.as_bytes()).unwrap_or("");
                    encoding = Encoding::try_from_str(enc_name).unwrap_or(Encoding::Ascii8);
                }
            } else {
                let val = self.read_value(vm, globals)?;
                user_ivars.push((sym, val));
            }
        }
        Ok((encoding, user_ivars))
    }

    /// Read a user-marshal object ('U' tag, TYPE_USRMARSHAL).
    /// Format: `symbol(class_name) + inner-value`.
    /// On load CRuby allocates a fresh instance of the class and
    /// then drives `instance.marshal_load(value)` — `instance` is
    /// returned (the `marshal_load` return value is ignored).
    #[inline(never)]
    fn read_usr_marshal(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        extended: bool,
    ) -> LoadResult<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let module = resolve_class(vm, globals, class_sym)?;
        let class_name = class_sym.get_name();
        // Rational / Complex dump via #marshal_dump but are immutable
        // numerics with no Ruby-level allocator or #marshal_load; rebuild
        // them through their Kernel constructor (`Rational(n, d)` /
        // `Complex(r, i)`) from the two-element payload array.
        if class_name == "Rational" || class_name == "Complex" {
            let idx = self.objects.len();
            self.user_protocol_slots.insert(idx);
            self.objects.push(Value::nil()); // reserve the link slot
            let value = self.read_value(vm, globals)?;
            let parts = value
                .try_array_ty()
                .ok_or_else(|| MonorubyErr::wrong_argument_type(&globals.store, value, "Array"))?;
            if parts.len() != 2 {
                return Err(boxed_arg_err(format!(
                    "marshaled {} must have an array whose length is 2 but {}",
                    class_name.to_lowercase(),
                    parts.len()
                )));
            }
            // The constructor converts (a String, nil's TypeError, …);
            // the loader takes the parts of the number as they are.
            if class_name == "Rational" {
                if !parts.iter().all(|v| v.is_integer()) {
                    return Err(boxed_type_err("not an integer"));
                }
            } else {
                for v in parts.iter() {
                    Real::try_from(&globals.store, *v)?;
                }
            }
            let ctor = IdentId::get_id(&class_name);
            let args: Vec<Value> = parts.iter().copied().collect();
            let recv = globals.main_object;
            let result = vm.invoke_method_inner(globals, ctor, recv, &args, None, None)?;
            self.objects[idx] = result;
            return Ok(result);
        }
        // Allocate without running initialize (CRuby `allocate`
        // shape). `call_alloc_func` raises TypeError if the class
        // never declared an allocator — surface that verbatim.
        let instance = crate::builtins::class::call_alloc_func(globals, module.id())?;
        // Register the object *before* reading its payload so a
        // self-reference inside the payload links back to it (this
        // mirrors the dump side, which reserves the slot first).
        self.user_protocol_slots.insert(self.objects.len());
        self.objects.push(instance);
        // CRuby (`append_extmod`): the enclosing `'e'` modules are
        // applied before the payload is read and `marshal_load` runs, so
        // `marshal_load` already sees them.
        if extended {
            self.apply_extmod(vm, globals, instance, 0)?;
        }
        let marshal_load_id = IdentId::get_id("marshal_load");
        if !crate::coerce::obj_respond_to(vm, globals, instance, marshal_load_id)? {
            return Err(boxed_type_err(format!(
                "instance of {class_name} needs to have method 'marshal_load'"
            )));
        }
        let value = self.read_value(vm, globals)?;
        // Drive `instance.marshal_load(value)`. The return value is
        // discarded; the spec checks the receiver's resulting state.
        vm.invoke_method_inner(globals, marshal_load_id, instance, &[value], None, None)?;
        Ok(instance)
    }

    /// Read a wrapped C-data object ('d' tag, TYPE_DATA).
    /// Format: `symbol(class_name) + inner-value`.
    /// On load CRuby allocates a fresh instance of the class and
    /// drives `instance._load_data(value)`. The class must define
    /// `_load_data`; otherwise CRuby raises `TypeError`.
    #[inline(never)]
    fn read_data(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let value = self.read_value(vm, globals)?;
        let module = resolve_class(vm, globals, class_sym)?;
        let class_name = class_sym.get_name();
        // `_load_data` must be defined (CRuby raises TypeError with
        // this exact message when it is missing).
        let load_data_id = IdentId::get_id("_load_data");
        if globals
            .check_method_for_class(module.id(), load_data_id)
            .is_none()
        {
            return Err(boxed_type_err(format!(
                "class {} needs to have instance method '_load_data'",
                class_name
            )));
        }
        let instance = crate::builtins::class::call_alloc_func(globals, module.id())?;
        // It takes no slot of the link table, and the caller may keep it
        // in a local (a Hash key while its value is read) across Ruby.
        Self::hold(vm, instance);
        vm.invoke_method_inner(globals, load_data_id, instance, &[value], None, None)?;
        Ok(instance)
    }

    /// Read a user-class wrapper ('C' tag).
    /// Format: symbol(class_name) + inner value.
    /// The inner is a built-in value (String, Array, Hash, …) that was
    /// produced by an instance of a subclass; on load we reconstruct
    /// the inner natively and then swap its class to the named subclass.
    #[inline(never)]
    fn read_user_class(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        // The name is a qualified path, exactly as it is for every other
        // tag that names a class: walk the `::` segments rather than
        // asking `Object` for one constant of that whole spelling. A
        // nested subclass of a built-in — `ActiveSupport::SafeBuffer`,
        // the one Rails hands `Marshal.dump` for every cached template —
        // never resolved, so `Marshal.load` raised `undefined
        // class/module` on a dump monoruby had written itself.
        let module = resolve_class(vm, globals, class_sym)?;
        // Read the base value without freezing it (under `freeze: true`)
        // so its class can still be swapped; the outer `read_value`
        // freezes the final wrapped result.
        let saved_no_intern = std::mem::replace(&mut self.no_intern, true);
        self.identity_hash_next = class_sym.get_name() == "Hash"
            && matches!(self.data.get(self.pos), Some(b'{' | b'}'));
        let inner = self.read_value_inner(vm, globals);
        self.no_intern = saved_no_intern;
        let mut inner = inner?;
        // A `C :Hash` wrapper around a Hash is CRuby's marker for a
        // compare_by_identity hash (not an actual class change).
        if module.id() == HASH_CLASS && inner.ty() == Some(ObjTy::HASH) {
            inner.as_hash().compare_by_identity(vm, globals)?;
            return Ok(inner);
        }
        // 'C' only ever wraps a built-in whose *storage* the new class
        // shares, because all the swap does is retag the already-allocated
        // inner. A dump naming a class of some other shape — the same
        // constant reassigned between dump and load, or a hand-written
        // payload — would leave an RValue whose class says Array over
        // storage that is a Hash, and the next `Array#size` on it reads
        // the wrong union arm. CRuby refuses such a pairing (marshal.c,
        // `TYPE_UCLASS`: a special const, T_OBJECT or T_CLASS payload is
        // rejected outright, and otherwise an instance of the named class
        // must have the same `TYPE()` as the payload); `instance_ty` is
        // inherited down each built-in's subclasses, so comparing it is
        // that allocate-and-compare without the allocation.
        let payload_ty = inner.ty();
        let class_ty = globals.store[module.id()].instance_ty();
        let swappable = !matches!(
            payload_ty,
            None | Some(ObjTy::OBJECT) | Some(ObjTy::CLASS) | Some(ObjTy::MODULE)
        );
        // The class CRuby allocates an instance of to compare with.
        if swappable
            && globals.store[module.id()].alloc_func().is_none()
            && !cruby_allocates(module)
        {
            return Err(no_allocator_err(globals, module.id()));
        }
        // A Set shares a Hash's storage here but is no Hash: CRuby's
        // `T_SET` never matches a `T_HASH` payload.
        if !swappable || class_ty != payload_ty || module_inherits(module, SET_CLASS) {
            return Err(boxed_arg_err("dump format error (user class)"));
        }
        inner.change_class(module.id());
        Ok(inner)
    }

    /// Read a Regexp ('/' tag).
    ///
    /// Format: `length(varint) + source-bytes + 1-byte options`.
    /// The options byte uses CRuby's bit layout — `/i` = 0x01,
    /// `/x` = 0x02, `/m` = 0x04, `FIXEDENCODING` = 0x10,
    /// `NOENCODING` = 0x20. monoruby's `RegexpInner::*_FLAG` bits
    /// happen to use the same values for the first three, so the
    /// CRuby byte can be passed through verbatim.
    #[inline(never)]
    fn read_regexp(&mut self) -> LoadResult<Value> {
        let bytes = self.read_byte_string()?.to_vec();
        let opt_byte = self.read_byte()? as u32;
        // A bare `/` payload carries no encoding ivar, which — as for a
        // bare `"` string — means ASCII-8BIT, not US-ASCII.
        let val = build_marshal_regexp(&bytes, opt_byte, Encoding::Ascii8)?;
        // A Regexp takes a link slot like any other object; it used to
        // take none, so a dump holding the same Regexp twice failed to
        // load ("bad object reference").
        self.objects.push(val);
        Ok(val)
    }

    /// Read an extended-object wrapper ('e' tag).
    /// Format: symbol(module_name) + inner value (possibly another 'e').
    /// On load, fetch the module by name and drive `inner.extend(module)`
    /// through the standard dispatch so the module is added to the
    /// inner's singleton-class ancestor chain.
    #[inline(never)]
    fn read_extended(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let module_sym = self.read_symbol(vm, globals)?;
        let module_name = module_sym.get_name();
        let module = resolve_class_path(vm, globals, &module_sym.get_ident_name_clone())?;
        if module.as_val().is_class().is_some() {
            // CRuby: a Class here records a module prepended to the
            // object's own class; it must name that very class.
            let inner = self.read_value_inner(vm, globals)?;
            let class = inner.real_class(&globals.store);
            if class.id() != module.id() {
                return Err(boxed_arg_err(format!(
                    "prepended class {} differs from class {}",
                    module_name,
                    class.id().get_name(&globals.store)
                )));
            }
            return Ok(inner);
        }
        // Read without freezing so `extend` can still modify the singleton
        // class; the outer `read_value` freezes the final result.
        let base = self.extmod.len();
        self.extmod.push(module.as_val());
        self.extmod_armed = true;
        let inner = self.read_value_inner(vm, globals);
        self.extmod_armed = false;
        let inner = match inner {
            Ok(v) => v,
            Err(e) => {
                self.extmod.truncate(base);
                return Err(e);
            }
        };
        // Whatever a `'U'` object did not already take is applied now,
        // innermost module first.
        self.apply_extmod(vm, globals, inner, base)?;
        Ok(inner)
    }

    /// Extend `obj` with the pending `'e'` modules above `base`,
    /// innermost first (CRuby pops `extmod`).
    fn apply_extmod(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        obj: Value,
        base: usize,
    ) -> LoadResult<()> {
        // Drive Kernel#extend so the singleton-class plumbing matches a
        // hand-coded `obj.extend(Mod)` exactly (Module#extended hook,
        // ancestor placement, etc.).
        let extend_id = IdentId::get_id("extend");
        while self.extmod.len() > base {
            let m = self.extmod.pop().unwrap();
            vm.invoke_method_inner(globals, extend_id, obj, &[m], None, None)?;
        }
        Ok(())
    }

    /// Read a Struct subclass instance ('S' tag, TYPE_STRUCT).
    ///
    /// Format: `symbol(class_name) + member_count(varint) +
    /// (member_sym + value)*`.
    ///
    /// The class name is the fully-qualified path (e.g.
    /// `Struct::Useful`); we resolve it by walking `::` segments
    /// from `Object`. CRuby raises `TypeError` if the declared
    /// member symbols don't match the class's actual `/members`,
    /// so we mirror that.
    ///
    /// The class is resolved in `read_struct_head`, so that this frame,
    /// which stays on the machine stack while the members are read, is
    /// small (see `read_user_object`).
    #[inline(never)]
    fn read_struct(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let head = self.read_struct_head(vm, globals)?;
        let mut instance = head.instance;
        for i in 0..head.member_count {
            let member_sym = self.read_symbol(vm, globals)?;
            let val = self.read_value(vm, globals)?;
            // SAFETY: `members` was populated by `Struct.new`, which
            // validates each entry is a Symbol; CRuby blocks Ruby-
            // level mutation of `/`-prefixed ivars (`NameError`), so
            // the slot is guaranteed to be `Value::symbol(...)`.
            let expected_sym = head.members.get(i).unwrap().try_symbol().unwrap();
            if expected_sym != member_sym {
                return Err(struct_member_mismatch(
                    head.class_sym,
                    member_sym,
                    expected_sym,
                ));
            }
            instance.set_struct_slot(i, val);
        }
        // A `Data` is a frozen value object, whatever `freeze:` says; a
        // `Struct` is not.
        if super::data_class::is_data_subclass(&globals.store, head.class_id) {
            instance.set_frozen();
        }
        self.objects[head.obj_idx] = instance;
        Ok(instance)
    }

    /// The class of an `S`, checked against the member count, and its
    /// instance in its slot of the link table.
    #[inline(never)]
    fn read_struct_head(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<StructHead> {
        let class_sym = self.read_symbol(vm, globals)?;
        let member_count = self.read_length()?;
        // Reserve the object slot up front so any backrefs from member
        // values resolve to the (still-empty) instance.
        let obj_idx = self.objects.len();
        self.objects.push(Value::nil());

        let module = resolve_class(vm, globals, class_sym)?;
        let class_name = class_sym.get_name();

        // The declared member list lives on the class (or an
        // ancestor — direct `class A < SomeStruct` subclasses
        // inherit `/members` from their `Struct.new`-produced
        // superclass). Walking the chain matches the existing
        // `Struct#get_members` lookup. Absence ⇒ not a Struct.
        // `rb_obj_alloc` comes first: a class with no allocator says so.
        if globals.store[module.id()].alloc_func().is_none() {
            return Err(boxed_type_err(format!(
                "allocator undefined for {class_name}"
            )));
        }
        let members = lookup_struct_members(globals, module)
            .ok_or_else(|| boxed_type_err(format!("class {} not a struct", class_name)))?;

        // CRuby's struct loader enforces that the marshalled member
        // names exactly match the class's declared members (same
        // order, same symbols). Mismatch → TypeError.
        if members.len() != member_count {
            return Err(boxed_type_err(format!(
                "struct {} not compatible (struct size differs)",
                class_name
            )));
        }
        let class_id = module.id();
        let instance = Value::struct_object(class_id, member_count);
        // Register right away: the rooted link table keeps the fresh
        // instance alive across the member `read_value`s that follow.
        self.objects[obj_idx] = instance;
        Ok(StructHead {
            obj_idx,
            member_count,
            class_sym,
            class_id,
            members,
            instance,
        })
    }

    /// Read a 'c' (TYPE_CLASS) or 'm' (TYPE_MODULE) payload: a
    /// length-prefixed name. It is UTF-8 inside an `I` wrapper, which is
    /// how a name that is not ASCII is dumped, and plain bytes otherwise.
    fn read_class_or_module_name(&mut self) -> LoadResult<IdentName> {
        let is_utf8 = std::mem::take(&mut self.class_name_is_utf8);
        let bytes = self.read_byte_string()?;
        Ok(match std::str::from_utf8(bytes) {
            Ok(s) if is_utf8 || s.is_ascii() => IdentName::Utf8(s.to_string()),
            _ => IdentName::Bytes(bytes.to_vec()),
        })
    }

    /// Read a 'c' (TYPE_CLASS) reference. The payload names a class
    /// by its qualified path; the constant must exist and must be a
    /// class (not a module). Mirrors CRuby's `r_object0` TYPE_CLASS
    /// branch (`ArgumentError` on missing constant, `TypeError` if
    /// the resolved constant is a Module).
    #[inline(never)]
    fn read_class_ref(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let name = self.read_class_or_module_name()?;
        let module = resolve_class_path(vm, globals, &name)?;
        if module.as_val().ty() == Some(ObjTy::MODULE) {
            return Err(boxed_arg_err(format!(
                "{} does not refer to class",
                name.to_string_lossy()
            )));
        }
        let val = module.as_val();
        self.objects.push(val);
        Ok(val)
    }

    /// Read a 'm' (TYPE_MODULE) reference — mirror of `read_class_ref`
    /// but rejects Class with `TypeError`.
    #[inline(never)]
    fn read_module_ref(&mut self, vm: &mut Executor, globals: &mut Globals) -> LoadResult<Value> {
        let name = self.read_class_or_module_name()?;
        let module = resolve_class_path(vm, globals, &name)?;
        if module.as_val().ty() != Some(ObjTy::MODULE) {
            return Err(boxed_arg_err(format!(
                "{} does not refer to module",
                name.to_string_lossy()
            )));
        }
        let val = module.as_val();
        self.objects.push(val);
        Ok(val)
    }

    /// Read a 'M' (TYPE_MODULE_OLD) reference — legacy CRuby 1.8 tag
    /// that accepts either a class or a module.
    #[inline(never)]
    fn read_class_or_module_ref(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> LoadResult<Value> {
        let name = self.read_class_or_module_name()?;
        let module = resolve_class_path(vm, globals, &name)?;
        let val = module.as_val();
        self.objects.push(val);
        Ok(val)
    }
}

/// Walk a `::`-separated constant path starting at `Object`
/// (`rb_path_to_class`): a segment that is not there is the
/// ArgumentError `undefined class/module …` (naming the path up to it),
/// and one that is no class or module the TypeError `… does not refer
/// to class/module`. A segment registered as an autoload is loaded, as
/// `rb_const_search` does there — several builtin classes (`Pathname`,
/// `Monitor`, …) are autoloads until first named.
fn resolve_class_path(
    vm: &mut Executor,
    globals: &mut Globals,
    path: &IdentName,
) -> Result<Module> {
    let bytes = path.as_bytes();
    if matches!(bytes.first(), None | Some(b'#')) {
        return Err(MonorubyErr::argumenterr(format!(
            "can't retrieve anonymous class {}",
            path.to_string_lossy()
        )));
    }
    let mut current: Option<Module> = None;
    let mut start = 0;
    while start < bytes.len() {
        let len = bytes[start..].iter().position(|b| *b == b':');
        let name_end = len.map_or(bytes.len(), |len| start + len);
        // What the message names goes up to and with the `::`.
        let end = match &bytes[name_end..] {
            [] => name_end,
            [_, b':', ..] => name_end + 2,
            _ => return Err(undefined_path_err(globals, path, name_end)),
        };
        // No constant is found by a name that is not UTF-8.
        let name = std::str::from_utf8(&bytes[start..name_end])
            .ok()
            .filter(|name| path.is_utf8() || name.is_ascii());
        let val = match name {
            Some(name) => {
                let class_id = current.map_or(OBJECT_CLASS, |m| m.id());
                vm.get_constant(globals, class_id, IdentId::get_id(name))?
            }
            None => None,
        };
        let module = val
            .ok_or_else(|| undefined_path_err(globals, path, end))?
            .is_class_or_module()
            .ok_or_else(|| {
                MonorubyErr::typeerr(format!(
                    "{} does not refer to class/module",
                    path.to_string_lossy()
                ))
            })?;
        current = Some(module);
        start = end;
    }
    current.ok_or_else(|| undefined_path_err(globals, path, bytes.len()))
}

/// Nothing is found at the first *end* bytes of *path*. The message shows
/// them as they are when every character prints in the result encoding of
/// `inspect`, and escapes all but printable ASCII otherwise
/// (`rb_str_escape`).
#[cold]
#[inline(never)]
fn undefined_path_err(globals: &mut Globals, path: &IdentName, end: usize) -> MonorubyErr {
    use std::fmt::Write;
    let mut msg = "undefined class/module ".to_string();
    let bytes = &path.as_bytes()[..end];
    let text = match std::str::from_utf8(bytes) {
        Ok(s) if path.is_utf8() && !path.as_bytes().is_ascii() => Some(s),
        _ => None,
    };
    if let Some(s) = text
        && super::encoding::inspect_resenc(globals) == Encoding::UTF8
        && s.chars()
            .all(|c| c == '\u{85}' || crate::value::rvalue::unicode_prints(c))
    {
        msg.push_str(s);
        return MonorubyErr::argumenterr(msg);
    }
    let chars: Vec<u32> = match text {
        Some(s) => s.chars().map(|c| c as u32).collect(),
        None => bytes.iter().map(|b| *b as u32).collect(),
    };
    for c in chars {
        let _ = match c {
            0x20..=0x7e => write!(msg, "{}", c as u8 as char),
            0x00 => write!(msg, "\\0"),
            0x07 => write!(msg, "\\a"),
            0x08 => write!(msg, "\\b"),
            0x09 => write!(msg, "\\t"),
            0x0a => write!(msg, "\\n"),
            0x0b => write!(msg, "\\v"),
            0x0c => write!(msg, "\\f"),
            0x0d => write!(msg, "\\r"),
            0x1b => write!(msg, "\\e"),
            0x7f => write!(msg, "\\c?"),
            _ if text.is_none() => write!(msg, "\\x{c:02X}"),
            0x10000.. => write!(msg, "\\u{{{c:X}}}"),
            _ => write!(msg, "\\u{c:04X}"),
        };
    }
    MonorubyErr::argumenterr(msg)
}

/// The number a Float's text starts with (CRuby reads it with
/// `strtod`): what follows it is ignored, and it is 0.0 when the text
/// starts with none.
fn leading_float(text: &[u8]) -> f64 {
    let blank = |b: &u8| b.is_ascii_whitespace() || *b == 0x0b;
    let text = &text[text.iter().take_while(|b| blank(b)).count()..];
    let is_decimal = |b: &u8| b.is_ascii_digit() || matches!(b, b'+' | b'-' | b'.' | b'e' | b'E');
    let len = text.iter().position(|b| !is_decimal(b));
    let decimal = std::str::from_utf8(&text[..len.unwrap_or(text.len())]).unwrap();
    if let Some(len) = len
        && matches!(&text[..len], b"0" | b"+0" | b"-0")
        && matches!(text[len], b'x' | b'X')
    {
        let f = super::kernel::leading_hex_float(&text[len + 1..]).unwrap_or(0.0);
        return if text[0] == b'-' && f != 0.0 { -f } else { f };
    }
    decimal
        .parse()
        .unwrap_or_else(|_| super::parse_f64(decimal).0)
}

/// `path2class`: [`resolve_class_path`], and a module where a class is
/// wanted is the ArgumentError `… does not refer to class`.
fn resolve_class(vm: &mut Executor, globals: &mut Globals, path: IdentId) -> Result<Module> {
    let module = resolve_class_path(vm, globals, &path.get_ident_name_clone())?;
    if module.as_val().ty() == Some(ObjTy::MODULE) {
        return Err(MonorubyErr::argumenterr(format!(
            "{} does not refer to class",
            path.get_name()
        )));
    }
    Ok(module)
}

/// State of the builtin exception classes that CRuby keeps in instance
/// variables named without an `@` — which no Ruby code can read, and
/// `instance_variables` does not list, but which `Marshal` dumps under
/// those names: `KeyError#key` / `#receiver`, `NameError#name`,
/// `NoMethodError#args` / `#private_call?`, `SystemExit#status`,
/// `UncaughtThrowError#tag` / `#value`, `StopIteration#result`,
/// `SystemCallError#errno`, `SignalException#signo`,
/// `NoMatchingPatternKeyError#matchee` / `#key`, and what a transcoding
/// error knows about the conversion that failed. `LocalJumpError` and
/// `LoadError` / `SyntaxError` keep theirs in real instance variables
/// (`@exit_value`, `@reason`, `@path`), here as there (#2006), so they
/// are dumped and loaded as any instance variable is.
///
/// monoruby keeps the same state in hidden slots (doc/hidden_ivars.md).
/// The table is in the order CRuby dumps the fields of one exception.
struct ExceptionField {
    /// The name on the wire.
    wire: &'static str,
    /// The hidden slot the accessor reads.
    slot: &'static str,
    /// The (top-level) class whose instances carry the field; `None` for
    /// a field that is taken from whichever exception has it.
    class: Option<&'static str>,
    /// What an instance that never had the field set dumps: CRuby's
    /// `initialize` stores some fields unconditionally.
    unset: UnsetField,
}

#[derive(Clone, Copy, PartialEq)]
enum UnsetField {
    /// Not dumped at all.
    Skip,
    Nil,
    False,
    Zero,
}

#[coverage(off)] // evaluated at compile time only (`EXCEPTION_FIELDS`)
const fn field(
    wire: &'static str,
    slot: &'static str,
    class: Option<&'static str>,
    unset: UnsetField,
) -> ExceptionField {
    ExceptionField {
        wire,
        slot,
        class,
        unset,
    }
}

const EXCEPTION_FIELDS: [ExceptionField; 19] = [
    field("key", "/key", Some("KeyError"), UnsetField::Skip),
    field("receiver", "/receiver", Some("KeyError"), UnsetField::Skip),
    // A NameError's receiver is under an internal id in CRuby and is
    // not dumped; nor is a FrozenError's.
    field("name", "/name", Some("NameError"), UnsetField::Nil),
    field("args", "/args", Some("NoMethodError"), UnsetField::Nil),
    field(
        "private_call?",
        "/private_call",
        Some("NoMethodError"),
        UnsetField::False,
    ),
    field("status", "/status", Some("SystemExit"), UnsetField::Zero),
    field("tag", "/__tag", Some("UncaughtThrowError"), UnsetField::Nil),
    field(
        "value",
        "/__value",
        Some("UncaughtThrowError"),
        UnsetField::Nil,
    ),
    field("result", "/result", Some("StopIteration"), UnsetField::Skip),
    field("errno", "/__errno", None, UnsetField::Skip),
    field("signo", "/__signo", None, UnsetField::Skip),
    field("matchee", "/__matchee", None, UnsetField::Skip),
    field("key", "/__key", None, UnsetField::Skip),
    field("error_bytes", "/error_bytes", None, UnsetField::Skip),
    field("readagain_bytes", "/readagain_bytes", None, UnsetField::Skip),
    field("incomplete_input", "/incomplete_input", None, UnsetField::Skip),
    field("error_char", "/error_char", None, UnsetField::Skip),
    field(
        "source_encoding_name",
        "/source_encoding_name",
        None,
        UnsetField::Skip,
    ),
    field(
        "destination_encoding_name",
        "/destination_encoding_name",
        None,
        UnsetField::Skip,
    ),
];

/// Whether `class` is the top-level class `name` or below it.
fn class_is_or_below(store: &Store, class: Module, name: &str) -> bool {
    let mut cur = Some(class);
    while let Some(c) = cur {
        if store[c.id()].get_name() == Some(name) {
            return true;
        }
        cur = c.superclass();
    }
    false
}

/// The fields of the table that an instance of `class` carries.
fn exception_fields_of(
    store: &Store,
    class: Module,
) -> impl Iterator<Item = &'static ExceptionField> + '_ {
    EXCEPTION_FIELDS.iter().filter(move |f| match f.class {
        Some(name) => class_is_or_below(store, class, name),
        None => true,
    })
}

/// The slot a field read off the wire goes to on an instance of `class`.
fn exception_field_slot(store: &Store, class: Module, wire: &str) -> Option<&'static str> {
    exception_fields_of(store, class)
        .find(|f| f.wire == wire)
        .map(|f| f.slot)
}

/// The same for the classes that are not exceptions: `Process::Status`
/// is dumped as an object with the fields `status` and `pid`. Each entry
/// is the class, the name on the wire and the slot.
const OBJECT_FIELDS: [(&str, &str, &str); 2] = [
    ("Process::Status", "status", "/__status"),
    ("Process::Status", "pid", "/__pid"),
];

fn object_fields(class_name: &str) -> impl Iterator<Item = (&'static str, &'static str)> + '_ {
    OBJECT_FIELDS
        .iter()
        .filter(move |(class, _, _)| *class == class_name)
        .map(|(_, wire, slot)| (*wire, *slot))
}

/// Whether the class has any such field — asked once per object, so
/// that the others pay nothing per instance variable.
fn has_object_fields(class_name: &str) -> bool {
    OBJECT_FIELDS.iter().any(|(class, _, _)| *class == class_name)
}

/// Whether `obj` is an instance of a class marked — in the Ruby file
/// that defines it, with the class-level hidden variable
/// `@__no_dump_data` — as one CRuby backs with a C struct that has no
/// `_dump_data`.
fn has_no_dump_data(store: &Store, obj: Value) -> bool {
    let marker = IdentId::get_id("/__no_dump_data");
    let mut class = Some(obj.real_class(store));
    while let Some(c) = class {
        if store.get_ivar(c.as_val(), marker).is_some() {
            return true;
        }
        class = c.superclass();
    }
    false
}

/// Where a field with no accessor is kept: CRuby copies every instance
/// variable of a loaded exception, whatever its name, and dumps it
/// again. `bt_locations` is the one that matters — a loaded exception
/// carries it as nil, and says so when dumped.
pub(crate) const EXTRA_FIELD_PREFIX: &str = "/marshal/";

/// Walk a Struct subclass's ancestor chain looking for the
/// `/members` ivar (an Array of Symbols set by `Struct.new`).
/// Returns `None` if the class isn't a Struct — i.e. neither it
/// nor any ancestor below `STRUCT_CLASS` carries `/members`.
///
/// Mirrors `super::struct_class::get_members`, which a follow-up
/// can consolidate once the marshal module gets access to it.
/// Return true if `class` is `Exception` or one of its subclasses.
fn is_exception_class(_globals: &Globals, class: Module) -> bool {
    module_inherits(class, EXCEPTION_CLASS)
}

/// Whether `class` is one of those CRuby has an allocator for although
/// `new` is undefined (or, for Module, takes another way here), and that
/// have none in monoruby.
fn cruby_allocates(class: Module) -> bool {
    [MODULE_CLASS, MATCHDATA_CLASS, COMPLEX_CLASS, RATIONAL_CLASS]
        .into_iter()
        .any(|c| module_inherits(class, c))
}

/// Is `class` the class `ancestor` or one of its subclasses?
fn module_inherits(class: Module, ancestor: ClassId) -> bool {
    let mut cur = Some(class);
    while let Some(c) = cur {
        if c.id() == ancestor {
            return true;
        }
        cur = c.superclass();
    }
    false
}

fn lookup_struct_members(globals: &Globals, mut class: Module) -> Option<Array> {
    loop {
        if let Some(v) = globals
            .store
            .get_ivar(class.as_val(), IdentId::_MEMBERS)
            && let Some(arr) = v.try_array_ty()
        {
            return Some(arr);
        }
        match class.superclass() {
            Some(s) if s.id() != STRUCT_CLASS => class = s,
            _ => return None,
        }
    }
}

// ============================================================
// Marshal writer helpers
// ============================================================

/// Write a Marshal-format integer (used for lengths and fixnum values).
///
/// Encoding rules:
/// - 0 → 0x00
/// - 1..122 → n + 5
/// - -123..-1 → n - 5
/// - |n| > 122 → sign byte (1..4 or -1..-4) followed by that many LE bytes
fn marshal_write_fixnum(buf: &mut Vec<u8>, n: i32) {
    if n == 0 {
        buf.push(0x00);
    } else if n > 0 && n <= 122 {
        buf.push((n + 5) as u8);
    } else if n < 0 && n >= -123 {
        buf.push((n - 5) as u8);
    } else if n > 0 {
        let bytes = n.to_le_bytes();
        let len = if n <= 0xff {
            1
        } else if n <= 0xffff {
            2
        } else if n <= 0xffffff {
            3
        } else {
            4
        };
        buf.push(len);
        buf.extend_from_slice(&bytes[..len as usize]);
    } else {
        // negative, |n| > 123
        let bytes = n.to_le_bytes();
        let len = if n >= -0x100 {
            1
        } else if n >= -0x10000 {
            2
        } else if n >= -0x1000000 {
            3
        } else {
            4
        };
        buf.push((-len) as u8);
        buf.extend_from_slice(&bytes[..len as usize]);
    }
}

/// Write a Bignum in Marshal format.
///
/// Format: 'l' + sign_byte('+'/'-') + marshal_int(word_count) + LE 16-bit words
fn marshal_write_bignum(buf: &mut Vec<u8>, n: &BigInt) {
    use num::bigint::Sign;
    buf.push(b'l');
    let (sign, le_bytes): (num::bigint::Sign, Vec<u8>) = n.to_bytes_le();
    buf.push(if sign == Sign::Minus { b'-' } else { b'+' });
    // word count in 16-bit (2-byte) units, rounded up
    let word_count = (le_bytes.len() + 1) / 2;
    marshal_write_fixnum(buf, word_count as i32);
    // Write bytes, padding to even length if needed
    buf.extend_from_slice(&le_bytes);
    if le_bytes.len() % 2 != 0 {
        buf.push(0x00);
    }
}

/// Format a float for Marshal in the same way as CRuby's ruby_dtoa (shortest representation).
///
/// CRuby uses David Gay's dtoa mode 0 which produces the shortest decimal string
/// that uniquely identifies the float, formatted like `%g` (switching to exponential
/// when exponent < -4 or when there are trailing zeros in integer part).
///
/// Examples: 1.0 → "1", 10.0 → "1e1", 12.0 → "12", 0.1 → "0.1", 1.23e5 → "1.23e5"
fn float_to_marshal_string(f: f64) -> String {
    let neg = f.is_sign_negative();
    let f_abs = f.abs();

    // Get shortest digits from dtoa
    let s = dtoa::Buffer::new().format(f_abs).to_string();

    // Parse the dtoa output to extract significant digits and decimal exponent.
    // dtoa produces forms like "1.0", "123.0", "0.001", "0.1", "3.14159265358979",
    // or "1.23e100" for very large/small numbers.
    let (digits, exponent) = parse_dtoa_output(&s);

    // Format using ruby_dtoa rules:
    // - If exponent >= significand length and exponent > 1: use exponential (e.g. 10.0 → "1e1")
    // - If exponent <= -5: use exponential (e.g. 1e-5 → "1e-5")
    // - Otherwise: use decimal notation
    let prefix = if neg { "-" } else { "" };
    let ndigits = digits.len() as i32;

    if exponent <= -4
        || (exponent > ndigits && exponent > 1)
        || (exponent >= 1 && has_trailing_zeros(&digits, exponent))
    {
        // Exponential form
        let exp = exponent - 1;
        let sig = if ndigits == 1 {
            digits.clone()
        } else {
            format!("{}.{}", &digits[..1], &digits[1..])
        };
        format!("{prefix}{sig}e{exp}")
    } else if exponent <= 0 {
        // 0.00...0digits form
        let zeros = (-exponent) as usize;
        format!("{prefix}0.{}{}", "0".repeat(zeros), digits)
    } else if exponent >= ndigits {
        // All digits before decimal, no fraction
        format!("{prefix}{}", digits)
    } else {
        // Mixed: some digits before decimal, some after
        let exp = exponent as usize;
        format!("{prefix}{}.{}", &digits[..exp], &digits[exp..])
    }
}

/// Check if the integer representation would have trailing zeros.
/// digits = significant digits, exponent = position of decimal point from left.
/// E.g., digits="1", exponent=2 means "100" → has trailing zeros.
fn has_trailing_zeros(digits: &str, exponent: i32) -> bool {
    exponent > digits.len() as i32
}

/// Parse dtoa output into (significant_digits, exponent).
/// The exponent is the power of 10 such that the value equals 0.{digits} * 10^exponent.
/// Actually, it's the number of digits before the decimal point in the standard form.
///
/// E.g.: "1.0" → ("1", 1), "123.0" → ("123", 3), "0.001" → ("1", -2),
///        "3.14" → ("314", 1), "1.23e100" → ("123", 101)
fn parse_dtoa_output(s: &str) -> (String, i32) {
    if let Some(e_pos) = s.find('e') {
        let mantissa = &s[..e_pos];
        let exp_str = &s[e_pos + 1..];
        let exp_val: i32 = exp_str.parse().unwrap();
        let (digits, dot_exp) = parse_decimal(mantissa);
        (digits, dot_exp + exp_val)
    } else {
        parse_decimal(s)
    }
}

/// Parse a decimal string (no 'e') into (significant_digits, exponent).
/// "1.0" → ("1", 1), "123.0" → ("123", 3), "0.001" → ("1", -2), "0.1" → ("1", 0)
fn parse_decimal(s: &str) -> (String, i32) {
    if let Some(dot_pos) = s.find('.') {
        let int_part = &s[..dot_pos];
        let frac_part = &s[dot_pos + 1..];
        // Combine all significant digits (strip leading zeros from combined)
        let mut all_digits = String::new();
        all_digits.push_str(int_part);
        all_digits.push_str(frac_part);
        // Remove trailing zeros from fraction part contribution
        let trimmed = all_digits.trim_end_matches('0');
        if trimmed.is_empty() || trimmed == "0" {
            return ("0".to_string(), 1);
        }
        // Remove leading zeros
        let trimmed = trimmed.trim_start_matches('0');
        let exponent = if int_part == "0" {
            // 0.XYZ case: exponent is -(number of leading zeros in frac)
            let leading_zeros = frac_part.len() - frac_part.trim_start_matches('0').len();
            -(leading_zeros as i32)
        } else {
            int_part.len() as i32
        };
        (trimmed.to_string(), exponent)
    } else {
        // No decimal point (shouldn't happen with dtoa, but handle it)
        let trimmed = s.trim_end_matches('0');
        if trimmed.is_empty() {
            ("0".to_string(), 1)
        } else {
            (trimmed.to_string(), s.len() as i32)
        }
    }
}

/// Write a float in Marshal format.
///
/// Format: 'f' + marshal_int(string_length) + string_bytes
/// Special cases: 0.0 → "0", -0.0 → "-0", inf → "inf", -inf → "-inf", nan → "nan"
fn marshal_write_float(buf: &mut Vec<u8>, f: f64) {
    buf.push(b'f');
    let s = if f == 0.0 {
        if f.is_sign_negative() {
            "-0".to_string()
        } else {
            "0".to_string()
        }
    } else if f.is_infinite() {
        if f.is_sign_negative() {
            "-inf".to_string()
        } else {
            "inf".to_string()
        }
    } else if f.is_nan() {
        "nan".to_string()
    } else {
        float_to_marshal_string(f)
    };
    marshal_write_fixnum(buf, s.len() as i32);
    buf.extend_from_slice(s.as_bytes());
}

/// Write a Symbol in Marshal format, with symbol table dedup.
///
/// If the symbol has been seen before, write ';' + index.
/// Otherwise, write ':' + marshal_int(length) + bytes and record it.
/// Intern a symbol from its raw name bytes under `enc`. UTF-8 / US-ASCII
/// names go through the normal (String) intern path so a loaded symbol is
/// identity-equal to the same literal symbol; other encodings (binary,
/// UTF-16, …) intern per (bytes, encoding) to preserve the distinction.
fn intern_symbol_bytes(bytes: &[u8], enc: Encoding) -> IdentId {
    // `Encoding::UTF8`, not `Utf8(_)`: a `UTF8-MAC` name is an
    // encoding of its own to CRuby, and interning it as a plain string
    // would hand it back as UTF-8 (#1562).
    if matches!(enc, Encoding::UTF8 | Encoding::UsAscii) {
        if let Ok(s) = std::str::from_utf8(bytes) {
            return IdentId::get_id(s);
        }
    }
    IdentId::get_id_from_bytes(bytes.to_vec(), enc)
}

fn marshal_write_symbol(buf: &mut Vec<u8>, id: IdentId, symbols: &mut Vec<IdentId>) {
    if let Some(idx) = symbols.iter().position(|&s| s == id) {
        buf.push(b';');
        marshal_write_fixnum(buf, idx as i32);
        return;
    }
    let name = id.get_ident_name_clone();
    let bytes = name.as_bytes();
    let ascii_only = bytes.is_ascii();
    // An ASCII-only symbol — or a binary (ASCII-8BIT) one — is written as
    // a plain ':' with no encoding ivar. A symbol carrying non-ASCII bytes
    // under a real encoding (UTF-8, or a named one) is wrapped in an 'I'
    // ivar block recording that encoding, and takes its symlink slot
    // *before* the encoding symbol.
    let enc = id.symbol_encoding().unwrap_or(Encoding::UTF8);
    if ascii_only || enc == Encoding::Ascii8 {
        buf.push(b':');
        marshal_write_fixnum(buf, bytes.len() as i32);
        buf.extend_from_slice(bytes);
        symbols.push(id);
    } else {
        buf.push(b'I');
        buf.push(b':');
        marshal_write_fixnum(buf, bytes.len() as i32);
        buf.extend_from_slice(bytes);
        symbols.push(id);
        marshal_write_fixnum(buf, 1); // 1 ivar
        marshal_write_encoding_ivar_pair(buf, enc, symbols);
    }
}

/// A `NameError::message` holding *mesg*, as its `_dump` writes it
/// (`name_err_mesg_dump` answers the rendered String): a `'u'` record
/// of the String's bytes, wrapped in `'I'` for its encoding. The object
/// takes a slot of the link table, as in CRuby; nothing can link to it.
fn marshal_write_name_err_mesg(
    buf: &mut Vec<u8>,
    mesg: Value,
    vm: &mut Executor,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
) {
    let inner = mesg.as_rstring_inner();
    // A built NameError message is US-ASCII, or UTF-8 with non-ASCII
    // text (`built_message_encoding`), never BINARY, so it always has
    // its `'I'`.
    let enc = inner.encoding();
    buf.push(b'I');
    buf.push(b'u');
    marshal_write_symbol(buf, IdentId::get_id("NameError::message"), symbols);
    marshal_write_fixnum(buf, inner.len() as i32);
    buf.extend_from_slice(inner.as_bytes());
    marshal_write_fixnum(buf, 1);
    marshal_write_encoding_ivar_pair(buf, enc, symbols);
    objects.add_unnamed(vm);
}

/// Write just the encoding instance-variable *pair* (symbol + value),
/// without the leading ivar count — used when other user ivars share the
/// same `I` block.
fn marshal_write_encoding_ivar_pair(buf: &mut Vec<u8>, enc: Encoding, symbols: &mut Vec<IdentId>) {
    match enc {
        // The short `E: true/false` form names UTF-8, US-ASCII and
        // BINARY and nothing else — a `UTF8_VARIANTS` member other
        // than UTF-8 itself has to go out under its own name, or it
        // would come back as US-ASCII (#1562).
        Encoding::UTF8 | Encoding::UsAscii | Encoding::Ascii8 => {
            marshal_write_symbol(buf, IdentId::get_id("E"), symbols);
            buf.push(if enc == Encoding::UTF8 { b'T' } else { b'F' });
        }
        _ => {
            marshal_write_symbol(buf, IdentId::get_id("encoding"), symbols);
            let name = enc.name().as_bytes();
            buf.push(b'"');
            marshal_write_fixnum(buf, name.len() as i32);
            buf.extend_from_slice(name);
        }
    }
}

/// `Marshal.dump`'s link table: what has been written, by slot, so that
/// a later reference to the same object is written as a link (`'@'` and
/// its slot). It holds the objects themselves, in an Array rooted on the
/// temp stack in `dump`'s scope: writing can run Ruby (a `marshal_dump` /
/// `_dump` of the program's) that collects, and the id of an object freed
/// there would name the next one made in its cell, which would then be
/// written as a link to it.
struct DumpLinks {
    ary: Array,
    /// Its slot on the temp stack.
    slot: usize,
}

impl DumpLinks {
    /// An empty table, rooted in the current temp scope (`dump`'s, which
    /// lasts for the whole walk).
    fn new(vm: &mut Executor) -> Self {
        let ary = Array::new_empty();
        let slot = vm.temp_len();
        vm.temp_push(ary.into());
        Self { ary, slot }
    }

    /// The slot *obj* was written in. Identity is `Value::id()`, the raw
    /// tagged bits, which is CRuby's key: pointer bits for heap values,
    /// value bits for flonums.
    fn find(&self, obj: Value) -> Option<usize> {
        let id = obj.id();
        self.ary.iter().position(|v| v.id() == id)
    }

    /// The next slot, for *obj*.
    fn add(&mut self, vm: &mut Executor, obj: Value) {
        self.growable(vm).push(obj);
    }

    /// The next slot, for an object the dump makes up, which no later
    /// reference can name.
    fn add_unnamed(&mut self, vm: &mut Executor) {
        self.growable(vm).push(Value::nil());
    }

    /// The table, to grow. It is an ordinary Array, which Ruby can find
    /// through `ObjectSpace.each_object`. One Ruby froze is the root of
    /// the slices taken of it since, which view its buffer, and growing
    /// it would move the buffer under them: the walk then goes on with a
    /// copy, rooted in its slot instead. Ruby's other changes to it can
    /// make the dump wrong, but not read freed memory: nothing here keeps
    /// a borrow of it across Ruby.
    fn growable(&mut self, vm: &mut Executor) -> &mut Array {
        if self.ary.as_val().is_frozen() {
            self.ary = Array::new_from_vec(self.ary.to_vec());
            vm.temp_set(self.slot, self.ary.into());
        }
        &mut self.ary
    }
}

/// Hold *val* on the temp stack while the object being written is (in
/// the scope `marshal_dump_value` opens for an object it writes in
/// full). An immediate is left off: no collection can free it.
fn marshal_hold(vm: &mut Executor, val: Value) {
    if val.try_rvalue().is_some() {
        vm.temp_push(val);
    }
}

/// Hold *obj*, an object about to be written in full, in the scope
/// opened for it. It may be what a `marshal_dump` answered, held by
/// nothing else, and an object written through its `_dump` takes its
/// link slot only once it is written (CRuby's TYPE_USERDEF): after the
/// ivars of the String `_dump` answered, and writing those can run Ruby
/// that collects.
fn marshal_hold_while_written(vm: &mut Executor, obj: Value) {
    vm.temp_push(obj);
}

/// A container with more values than this is held by one Array while it
/// is written, not by a temp entry per value (`Snapshot`).
const MARSHAL_SNAPSHOT_PUSH_MAX: usize = 256;

/// The values a container held when its writing began, to be written
/// one by one. Writing one can run Ruby (a `marshal_dump` / `_dump` of
/// the program's), which may take the rest off the container, so they
/// are held until the container is written, in the scope
/// `marshal_dump_value` opens for it: a few, one by one on the temp
/// stack; more, in one Array, so that a container of millions costs one
/// entry rather than leaving the temp stack that large.
///
/// That Array is an ordinary one, which Ruby can find through
/// `ObjectSpace.each_object` and change while the values are written —
/// growing it moves its buffer. So no borrow of the buffer is kept
/// across that Ruby: each value is read from the Array afresh, by index
/// (`get`), and is one the Array holds then. A value Ruby took out of it
/// is written as nil, as the count is written before the values.
enum Snapshot {
    Pushed(Vec<Value>),
    /// The Array, and how many values were put in it.
    Array(Array, usize),
}

impl Snapshot {
    fn hold(vm: &mut Executor, vals: Vec<Value>) -> Self {
        if vals.len() <= MARSHAL_SNAPSHOT_PUSH_MAX {
            for &val in &vals {
                marshal_hold(vm, val);
            }
            Self::Pushed(vals)
        } else {
            let len = vals.len();
            let ary = Array::new_from_vec(vals);
            vm.temp_push(ary.into());
            Self::Array(ary, len)
        }
    }

    /// How many values were taken.
    #[inline]
    fn len(&self) -> usize {
        match self {
            Self::Pushed(vals) => vals.len(),
            Self::Array(_, len) => *len,
        }
    }

    /// The *i*-th value taken (`i < len()`), read afresh.
    #[inline]
    fn get(&self, i: usize) -> Value {
        match self {
            Self::Pushed(vals) => vals[i],
            Self::Array(ary, _) => ary.get(i).copied().unwrap_or_default(),
        }
    }
}

impl Drop for Snapshot {
    /// The Array's storage goes as soon as the container is written, as a
    /// `Vec` snapshot's would, not at the next collection — unless Ruby
    /// froze the Array: a frozen Array is the root of the slices taken of
    /// it, which view its buffer, so it is left to the collector.
    fn drop(&mut self) {
        if let Self::Array(ary, _) = self
            && !ary.as_val().is_frozen()
        {
            ary.replace(vec![]);
        }
    }
}

/// *obj*'s instance variables, to be written one by one. Writing one
/// can run Ruby (a `marshal_dump` / `_dump` of the program's), which
/// may remove or replace the rest: they are held until *obj* is
/// written, or a collection there could free one held only by this
/// list.
fn marshal_ivars(vm: &mut Executor, globals: &Globals, obj: Value) -> Vec<(IdentId, Value)> {
    let ivars = globals.get_ivars(obj);
    for &(_, val) in &ivars {
        marshal_hold(vm, val);
    }
    ivars
}

/// Write a trailing ivar block — the ivar count followed by each
/// (symbol, dumped value) pair — inside an already-opened `'I'` wrapper.
fn marshal_write_ivar_block(
    buf: &mut Vec<u8>,
    ivars: &[(IdentId, Value)],
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    marshal_write_fixnum(buf, ivars.len() as i32);
    for (name, val) in ivars {
        marshal_write_symbol(buf, *name, symbols);
        marshal_dump_value(buf, *val, vm, globals, symbols, objects, limit)?;
    }
    Ok(())
}

/// Collect the modules `extend`ed onto `obj` — the iclasses sitting
/// between its singleton class and its real class, nearest-first (which
/// is the order CRuby emits the `'e'` tags in).
fn marshal_extended_modules(globals: &Globals, obj: Value) -> Vec<ClassId> {
    let mut mods = Vec::new();
    let klass = globals.store[obj.class()].get_module();
    if klass.is_singleton_like() {
        let mut cur = klass.superclass();
        while let Some(c) = cur {
            if c.is_iclass() {
                mods.push(c.id());
                cur = c.superclass();
            } else {
                break;
            }
        }
    }
    mods
}

/// CRuby refuses to serialize an object whose singleton class carries
/// state of its own — any singleton method, or any instance variable set
/// on the singleton class itself (`class << obj; @v = …; end`). Merely
/// *having* a singleton class (from `obj.singleton_class` or `extend`,
/// whose module methods live on an iclass, not the singleton class) is
/// fine and dumps normally. Returns a `TypeError` matching CRuby's
/// `"singleton can't be dumped"` when the object cannot be dumped.
fn marshal_check_singleton(globals: &Globals, obj: Value) -> DumpResult {
    if let Some(singleton) = globals.store.has_singleton(obj) {
        let has_methods = !globals.store.get_method_names(singleton.id()).is_empty();
        let has_ivars = !globals.get_ivars(singleton.as_val()).is_empty();
        if has_methods || has_ivars {
            return Err(boxed_type_err("singleton can't be dumped"));
        }
    }
    Ok(())
}

/// Emit the `'e'` (extended-module) and `'C'` (user-subclass) wrappers
/// that precede a built-in object's body. `base_class` is the built-in
/// class the tag is expected to be (`Array`, `Hash`, `String`, `Regexp`);
/// a real class other than that triggers the `'C'` tag. The `'I'` (ivar)
/// wrapper, when present, must already have been written by the caller —
/// it is the outermost of the three.
fn marshal_write_extended_and_class(
    buf: &mut Vec<u8>,
    globals: &Globals,
    obj: Value,
    base_class: ClassId,
    symbols: &mut Vec<IdentId>,
) -> DumpResult {
    for m in marshal_extended_modules(globals, obj) {
        let name = globals.get_class_name(m);
        if name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {}",
                name
            )));
        }
        buf.push(b'e');
        marshal_write_symbol(buf, IdentId::get_id(&name), symbols);
    }
    let real = obj.real_class(&globals.store).id();
    if real != base_class {
        let name = globals.get_class_name(real);
        if name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {}",
                name
            )));
        }
        buf.push(b'C');
        marshal_write_symbol(buf, IdentId::get_id(&name), symbols);
    }
    Ok(())
}

/// A `Set` on the wire is what `set.rb` used to write, and what CRuby
/// 4.0 (where `Set` is a core class) still writes so that the two can
/// read each other: an ordinary object (`'o'`) with the single instance
/// variable `@hash`, a Hash of the members to `true` whose default is
/// `false`. A `compare_by_identity` set carries that on the inner Hash
/// (`C :Hash`); the set's own instance variables go in an `'I'` block
/// around the object, not among its fields.
fn marshal_dump_set(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    marshal_check_singleton(globals, obj)?;
    let class_name = obj.get_real_class_name(&globals.store);
    if class_name.starts_with("#<") {
        return Err(boxed_type_err(format!(
            "can't dump anonymous class {class_name}"
        )));
    }
    // Snapshot the members: dumping one can re-enter user code, which
    // may remove the rest, so they are held.
    let (members, cbi): (Vec<Value>, bool) = {
        let inner = obj.as_hashmap_inner();
        (inner.keys(), inner.is_compare_by_identity())
    };
    let members = Snapshot::hold(vm, members);
    let ivars = marshal_ivars(vm, globals, obj);
    if !ivars.is_empty() {
        buf.push(b'I');
    }
    for m in marshal_extended_modules(globals, obj) {
        let name = globals.get_class_name(m);
        if name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {name}"
            )));
        }
        buf.push(b'e');
        marshal_write_symbol(buf, IdentId::get_id(&name), symbols);
    }
    buf.push(b'o');
    marshal_write_symbol(buf, IdentId::get_id(&class_name), symbols);
    marshal_write_fixnum(buf, 1);
    marshal_write_symbol(buf, IdentId::get_id("@hash"), symbols);
    // The inner Hash is an object of its own in CRuby's link table (a
    // fresh one per dump, so nothing ever links back to it): it takes a
    // slot, and every later link index counts it.
    objects.add_unnamed(vm);
    if cbi {
        buf.push(b'C');
        marshal_write_symbol(buf, IdentId::get_id("Hash"), symbols);
    }
    buf.push(b'}');
    marshal_write_fixnum(buf, members.len() as i32);
    // The inner Hash spends a level of `Marshal.dump(obj, limit)` too.
    if limit == 0 {
        return Err(dump_depth_err());
    }
    for i in 0..members.len() {
        let member = members.get(i);
        marshal_dump_value(buf, member, vm, globals, symbols, objects, limit - 1)?;
        // The `true` each member maps to, and
        if limit == 1 {
            return Err(dump_depth_err());
        }
        buf.push(b'T');
    }
    // the Hash's default: immediates, which are depth-checked as well.
    if limit == 1 {
        return Err(dump_depth_err());
    }
    buf.push(b'F');
    if !ivars.is_empty() {
        marshal_write_ivar_block(buf, &ivars, vm, globals, symbols, objects, limit)?;
    }
    Ok(())
}

/// Emit an object back-reference ('@' + link index) if `obj` has
/// already been written, otherwise register it in the link table and
/// return `false` so the caller writes the object body.
///
/// CRuby's Marshal keeps a per-dump table of every *non-immediate*
/// object it has serialized; a second reference to the same object
/// (by identity) is written as a `TYPE_LINK` (`@`) back-reference.
/// Only nil / true / false / Fixnum / Symbol are exempt — every other
/// value (String, Bignum, Float, Array, Hash, user object, …) takes a
/// link slot in dump order (see `DumpLinks::find` for the identity).
fn marshal_emit_link(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    objects: &mut DumpLinks,
) -> bool {
    if let Some(idx) = objects.find(obj) {
        buf.push(b'@');
        marshal_write_fixnum(buf, idx as i32);
        true
    } else {
        objects.add(vm, obj);
        false
    }
}

/// Rebuild a `Regexp` from a marshalled `/` payload: the raw source
/// bytes, CRuby's option byte, and the encoding its ivar block declared
/// (ASCII-8BIT when there was none). The matching engine always gets a
/// valid `&str`; `source_encoding` is what decides the Regexp's own
/// `#encoding`.
fn build_marshal_regexp(bytes: &[u8], opt_byte: u32, encoding: Encoding) -> Result<Value> {
    use crate::value::rvalue::RegexpInner;
    // A `/` payload carries whatever bytes the dump held, so it is the
    // one route that can still hand a broken source to `Regexp.new`'s
    // engine. CRuby preprocesses a marshalled source like any other and
    // raises `RegexpError: invalid multibyte character` on it rather
    // than building a Regexp nothing can match.
    super::regexp::check_regexp_source_bytes_valid(bytes, encoding, opt_byte)?;
    let src = match std::str::from_utf8(bytes) {
        Ok(s) => s.to_string(),
        // Non-UTF-8 source — decode lossily so onigmo gets a valid
        // `&str`; the raw bytes are kept as the Regexp's `#source`.
        Err(_) => String::from_utf8_lossy(bytes).into_owned(),
    };
    let inner = RegexpInner::with_option_kcode_source(
        src,
        opt_byte,
        naraku_regex::OnigmoEncoding::UTF8,
        None,
        Some(encoding),
        Some(bytes.to_vec()),
    )?;
    Ok(Value::regexp(inner))
}

/// If `obj` defines the user serialization protocol `#marshal_dump`
/// (preferred) or `#_dump`, serialize it via the matching tag
/// (`'U'` / `'u'`), register its link slot, and return `true`. Returns
/// `false` when neither is defined so the caller falls back to the
/// built-in encoding. The caller must have already resolved any
/// back-reference for `obj`.
fn marshal_try_user_protocol(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult<bool> {
    let marshal_dump_id = IdentId::get_id("marshal_dump");
    let dump_id = IdentId::get_id("_dump");
    if globals.check_method(obj, marshal_dump_id).is_some() {
        // Use the *real* class (skipping any singleton/iclass) so an
        // extended object reports e.g. `UserDefined`, matching Ruby-level
        // `#class`, not `#<Class:#<…>>`.
        let class_name = obj.get_real_class_name(&globals.store);
        if class_name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {}",
                class_name
            )));
        }
        let class_name_id = IdentId::get_id(&class_name);
        // 'U' (TYPE_USRMARSHAL): the object takes its link slot *before*
        // its #marshal_dump payload is serialized.
        objects.add(vm, obj);
        let payload = vm.invoke_method_inner(globals, marshal_dump_id, obj, &[], None, None)?;
        buf.push(b'U');
        marshal_write_symbol(buf, class_name_id, symbols);
        marshal_dump_value(buf, payload, vm, globals, symbols, objects, limit)?;
        return Ok(true);
    }
    if globals.check_method(obj, dump_id).is_some() {
        let class_name = obj.get_real_class_name(&globals.store);
        if class_name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {}",
                class_name
            )));
        }
        let class_name_id = IdentId::get_id(&class_name);
        // #_dump receives the recursion-depth limit (unlimited = -1 here)
        // and must return a String.
        let payload =
            vm.invoke_method_inner(globals, dump_id, obj, &[Value::integer(-1)], None, None)?;
        let s = payload
            .is_rstring_inner()
            .ok_or_else(|| MonorubyErr::typeerr("_dump() must return string"))?;
        let bytes = s.as_bytes().to_vec();
        let enc = s.encoding();
        // Time: CRuby wraps the 8-byte `_dump` payload in an 'I' block
        // carrying `:offset` (for non-UTC times) and `:zone` ivars (plus
        // any user ivars), since the payload alone can't recover the zone.
        if obj.ty() == Some(ObjTy::TIME) {
            let (is_utc, offset) = {
                let t = obj.as_time();
                (
                    crate::builtins::time::time_is_utc(t),
                    crate::builtins::time::time_marshal_offset(t),
                )
            };
            // The sub-microsecond nanoseconds, exactly: a `Time` whose
            // value is finer than a nanosecond dumps them as the
            // rational CRuby does, not as a truncated integer.
            let (sub_num, sub_den) = crate::builtins::time::time_marshal_subnano(globals, obj);
            let user_ivars = marshal_ivars(vm, globals, obj);
            buf.push(b'I');
            buf.push(b'u');
            marshal_write_symbol(buf, class_name_id, symbols);
            marshal_write_fixnum(buf, bytes.len() as i32);
            buf.extend_from_slice(&bytes);
            // ivar count: user ivars + optional sub-microsecond
            // (:nano_num/:nano_den) + optional :offset + :zone.
            let has_nano = sub_num != num::BigInt::from(0);
            // `:submicro` is the same nanoseconds again, as packed
            // decimal digits, for a reader older than `:nano_num`.
            // CRuby writes it whenever there are whole ones to write.
            let submicro = if has_nano {
                let whole = (&sub_num / &sub_den).to_u32().unwrap_or(0) % 1000;
                if whole == 0 {
                    None
                } else {
                    let b0 = ((whole / 100) << 4 | (whole / 10 % 10)) as u8;
                    let b1 = ((whole % 10) << 4) as u8;
                    Some(if b1 == 0 { vec![b0] } else { vec![b0, b1] })
                }
            } else {
                None
            };
            let count = user_ivars.len()
                + if has_nano { 2 } else { 0 }
                + usize::from(submicro.is_some())
                + if is_utc { 1 } else { 2 };
            marshal_write_fixnum(buf, count as i32);
            // CRuby order: user ivars first, then the sub-microsecond
            // nanoseconds, then :offset (non-UTC), then :zone.
            for (name, val) in user_ivars {
                marshal_write_symbol(buf, name, symbols);
                marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
            }
            if has_nano {
                marshal_write_symbol(buf, IdentId::get_id("nano_num"), symbols);
                let n = Value::bigint(sub_num.clone());
                marshal_dump_value(buf, n, vm, globals, symbols, objects, limit)?;
                marshal_write_symbol(buf, IdentId::get_id("nano_den"), symbols);
                let d = Value::bigint(sub_den.clone());
                marshal_dump_value(buf, d, vm, globals, symbols, objects, limit)?;
            }
            if let Some(bytes) = submicro {
                marshal_write_symbol(buf, IdentId::get_id("submicro"), symbols);
                // A binary string, written without the encoding
                // wrapper an ordinary String dump carries.
                buf.push(b'"');
                marshal_write_fixnum(buf, bytes.len() as i32);
                buf.extend_from_slice(&bytes);
                // It is still an object in the stream: it takes a link
                // slot (no live object shares it, so it is never linked
                // to), or every later `'@'` would be off by one.
                objects.add_unnamed(vm);
            }
            if !is_utc {
                marshal_write_symbol(buf, IdentId::get_id("offset"), symbols);
                marshal_dump_value(buf, offset, vm, globals, symbols, objects, limit)?;
            }
            // The zone's *name* — `"UTC"`, or the system zone's
            // abbreviation at that instant — as a US-ASCII string
            // (CRuby's `:E false`). A time at a plain offset has none.
            marshal_write_symbol(buf, IdentId::get_id("zone"), symbols);
            match crate::builtins::time::time_marshal_zone(vm, globals, obj)? {
                Some(zone) => {
                    marshal_dump_value(buf, zone, vm, globals, symbols, objects, limit)?
                }
                None => buf.push(b'0'), // nil
            }
            // TYPE_USERDEF: the object's own link slot follows the objects
            // embedded in its ivars.
            objects.add(vm, obj);
            return Ok(true);
        }
        // The String `_dump` returned may carry instance variables of
        // its own; CRuby writes them in the same `I` block as its
        // encoding (encoding first), and they were dropped here.
        let payload_ivars = marshal_ivars(vm, globals, payload);
        let has_enc_ivar = enc != Encoding::Ascii8;
        let ivar_count = has_enc_ivar as usize + payload_ivars.len();
        if ivar_count > 0 {
            buf.push(b'I');
        }
        buf.push(b'u');
        marshal_write_symbol(buf, class_name_id, symbols);
        marshal_write_fixnum(buf, bytes.len() as i32);
        buf.extend_from_slice(&bytes);
        if ivar_count > 0 {
            marshal_write_fixnum(buf, ivar_count as i32);
            if has_enc_ivar {
                marshal_write_encoding_ivar_pair(buf, enc, symbols);
            }
            for (name, val) in payload_ivars {
                marshal_write_symbol(buf, name, symbols);
                marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
            }
        }
        // 'u' (TYPE_USERDEF): the object's own link slot follows any
        // objects embedded in the returned string's ivars — CRuby
        // indexes those first and the object itself last.
        objects.add(vm, obj);
        return Ok(true);
    }
    Ok(false)
}

/// Write *obj*. A String or an object written in full (not as a link)
/// is written in a temp scope of its own: what is held for it — itself,
/// the values it holds and is still to write — is let go once it is
/// written, when the link table holds what was written. A link, an
/// immediate, a Float or an Integer runs no Ruby and holds nothing.
///
/// This function and the one that writes the body of a container
/// (`marshal_dump_container`, `marshal_dump_object`, …) are the two frames a
/// nesting level of the data costs on the machine stack. Everything else
/// is kept out of line for that reason: a local of any one kind of
/// object here would be paid for at every level of every other kind
/// (#2865).
fn marshal_dump_value(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    // `Marshal.dump(obj, limit)`: CRuby checks the remaining depth for
    // *every* object, immediates included, before writing anything, and
    // spends one level per nesting step. A negative limit (the default)
    // never reaches 0, so it never runs out.
    if limit == 0 {
        return Err(dump_depth_err());
    }
    let limit = limit - 1;
    // One level of this recursion per nesting level of the data, with no
    // Ruby frame in between to run into the stack limit.
    if crate::machine_stack::room() == 0 {
        return Err(boxed_stack_err());
    }
    match obj.unpack() {
        RV::Nil => {
            buf.push(b'0'); // 0x30
        }
        RV::Bool(true) => {
            buf.push(b'T'); // 0x54
        }
        RV::Bool(false) => {
            buf.push(b'F'); // 0x46
        }
        RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_) => marshal_dump_number(buf, obj, vm, objects),
        RV::Symbol(id) => {
            marshal_write_symbol(buf, id, symbols);
        }
        RV::String(_) => {
            if marshal_emit_link(buf, obj, vm, objects) {
                return Ok(());
            }
            return marshal_dump_string(buf, obj, vm, globals, symbols, objects, limit);
        }
        // Complex / Rational are their own RV variants but are dumped via
        // the #marshal_dump protocol ('U' tag), so route them through the
        // same user-protocol path as plain objects.
        RV::Complex(_) | RV::Rational(_) => {
            if let Some(idx) = objects.find(obj) {
                buf.push(b'@');
                marshal_write_fixnum(buf, idx as i32);
                return Ok(());
            }
            let written = vm.with_temp_scope(|vm| {
                marshal_hold_while_written(vm, obj);
                marshal_try_user_protocol(buf, obj, vm, globals, symbols, objects, limit)
            })?;
            if !written {
                return Err(marshal_no_dump_data(globals, obj));
            }
        }
        RV::Object(_rv) => {
            // Already dumped this object? → emit a back-reference.
            if let Some(idx) = objects.find(obj) {
                buf.push(b'@');
                marshal_write_fixnum(buf, idx as i32);
                return Ok(());
            }
            // What is held for the object (see `marshal_hold_while_written`)
            // is let go once it is written.
            return vm.with_temp_scope(|vm| -> DumpResult {
                marshal_hold_while_written(vm, obj);
                // User-defined serialization protocols ('U'/'u') take
                // precedence over the built-in container/object encodings.
                if marshal_try_user_protocol(buf, obj, vm, globals, symbols, objects, limit)? {
                    return Ok(());
                }
                // Register the object in the link table *before* writing
                // its body so that self-referential / cyclic structures
                // resolve to a back-reference instead of recursing forever.
                objects.add(vm, obj);
                match obj.ty() {
                    Some(ObjTy::ARRAY) => {
                        marshal_dump_container(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::CLASS) | Some(ObjTy::MODULE) => {
                        marshal_dump_class(buf, obj, globals, symbols)
                    }
                    Some(ObjTy::RANGE) => {
                        marshal_dump_range(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::HASH) if obj.is_kind_of(&globals.store, SET_CLASS) => {
                        marshal_dump_set(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::HASH) => {
                        marshal_dump_container(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::OBJECT) => {
                        marshal_dump_object(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::STRUCT) => {
                        marshal_dump_struct(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::REGEXP) => {
                        marshal_dump_regexp(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    Some(ObjTy::EXCEPTION) => {
                        marshal_dump_exception(buf, obj, vm, globals, symbols, objects, limit)
                    }
                    _ => Err(marshal_no_dump_data(globals, obj)),
                }
            });
        }
        _ => return Err(marshal_no_dump_data(globals, obj)),
    }
    Ok(())
}

/// The TypeError for an object with no wire form. T_FILE and T_MATCH
/// are not T_DATA in CRuby: no `_dump_data` could help them.
#[cold]
#[inline(never)]
fn marshal_no_dump_data(globals: &Globals, obj: Value) -> Box<MonorubyErr> {
    let class_name = obj.get_real_class_name(&globals.store);
    match obj.ty() {
        Some(ObjTy::IO | ObjTy::MATCHDATA) => boxed_type_err(format!("can't dump {class_name}")),
        _ => boxed_type_err(format!(
            "no _dump_data is defined for class {class_name}"
        )),
    }
}

/// An Integer or a Float.
#[inline(never)]
fn marshal_dump_number(buf: &mut Vec<u8>, obj: Value, vm: &mut Executor, objects: &mut DumpLinks) {
    match obj.unpack() {
        RV::Fixnum(n) => {
            // Fixnums that fit in 30-bit signed range use 'i' format
            // Larger fixnums must use bignum 'l' format
            if n >= -0x40000000 && n <= 0x3fffffff {
                buf.push(b'i');
                marshal_write_fixnum(buf, n as i32);
            } else {
                // Outside the 30-bit range it goes out as a bignum — and
                // a bignum, unlike a fixnum, takes a slot in the object
                // table, so every later link index shifts by one.
                objects.add(vm, obj);
                let big = BigInt::from(n);
                marshal_write_bignum(buf, &big);
            }
        }
        RV::BigInt(n) => {
            // Check if it fits in fixnum range
            use num::ToPrimitive;
            if let Some(i) = n.to_i32() {
                if i >= -0x40000000 && i <= 0x3fffffff {
                    buf.push(b'i');
                    marshal_write_fixnum(buf, i);
                    return;
                }
            }
            if marshal_emit_link(buf, obj, vm, objects) {
                return;
            }
            marshal_write_bignum(buf, n);
        }
        RV::Float(f) => {
            if marshal_emit_link(buf, obj, vm, objects) {
                return;
            }
            marshal_write_float(buf, f);
        }
        _ => unreachable!(),
    }
}

/// A String written in full: `I` (when it has an encoding or instance
/// variables), the `e` / `C` wrappers, `"`, the bytes, the ivar block.
#[inline(never)]
fn marshal_dump_string(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    let s = obj.as_rstring_inner();
    let bytes = s.as_bytes().to_vec();
    let enc = s.encoding();
    // The link table holds the String from here on; what is held
    // for its ivars is let go once they are written.
    vm.with_temp_scope(|vm| -> DumpResult {
        let ivars = marshal_ivars(vm, globals, obj);
        // A binary string needs no encoding ivar; any other
        // encoding does. User ivars share the same `I` block.
        let has_enc_ivar = enc != Encoding::Ascii8;
        let ivar_count = has_enc_ivar as usize + ivars.len();
        let has_i = ivar_count > 0;
        if has_i {
            buf.push(b'I');
        }
        marshal_write_extended_and_class(buf, globals, obj, STRING_CLASS, symbols)?;
        buf.push(b'"');
        marshal_write_fixnum(buf, bytes.len() as i32);
        buf.extend_from_slice(&bytes);
        if has_i {
            marshal_write_fixnum(buf, ivar_count as i32);
            if has_enc_ivar {
                marshal_write_encoding_ivar_pair(buf, enc, symbols);
            }
            for (name, val) in ivars {
                marshal_write_symbol(buf, name, symbols);
                marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
            }
        }
        Ok(())
    })
}

/// What is left to write of an Array or a Hash once its head is
/// written (`marshal_array_head`, `marshal_hash_head`), held.
struct ContainerBody {
    /// The elements, or each key followed by its value.
    vals: Snapshot,
    /// A Hash's default value.
    default: Option<Value>,
    ivars: Vec<(IdentId, Value)>,
}

/// The body of an Array (`[`, its length, the elements) or of a Hash
/// (`{`, or `}` with a default value, its size, the pairs).
///
/// What precedes the values is written by `marshal_array_head` or
/// `marshal_hash_head`, whose locals are gone by the time the values
/// are written: this frame stays on the machine stack for them, once
/// per nesting level of the data. The head fills *body* in place for
/// the same reason (a value it answered would be here twice, in the
/// slot it comes back in and where it is kept).
#[inline(never)]
fn marshal_dump_container(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    let mut body = ContainerBody {
        vals: Snapshot::Pushed(Vec::new()),
        default: None,
        ivars: Vec::new(),
    };
    if obj.ty() == Some(ObjTy::ARRAY) {
        marshal_array_head(buf, obj, vm, globals, symbols, &mut body)?;
    } else {
        marshal_hash_head(buf, obj, vm, globals, symbols, &mut body)?;
    }
    for i in 0..body.vals.len() {
        let val = body.vals.get(i);
        marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
    }
    if let Some(default) = body.default {
        marshal_dump_value(buf, default, vm, globals, symbols, objects, limit)?;
    }
    if !body.ivars.is_empty() {
        marshal_write_ivar_block(buf, &body.ivars, vm, globals, symbols, objects, limit)?;
    }
    Ok(())
}

/// `I`, `e` and `C` wrappers, `[` and the length of an Array.
#[inline(never)]
fn marshal_array_head(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    body: &mut ContainerBody,
) -> DumpResult {
    // Snapshot the elements so re-entrant user code
    // invoked while dumping can't invalidate the
    // borrow into the live array. That code may
    // remove the rest from it, so they are held.
    body.vals = Snapshot::hold(vm, obj.as_array_inner().iter().copied().collect());
    body.ivars = marshal_ivars(vm, globals, obj);
    if !body.ivars.is_empty() {
        buf.push(b'I');
    }
    marshal_write_extended_and_class(buf, globals, obj, ARRAY_CLASS, symbols)?;
    buf.push(b'[');
    marshal_write_fixnum(buf, body.vals.len() as i32);
    Ok(())
}

/// A Class (`c`) or a Module (`m`), by name.
#[inline(never)]
fn marshal_dump_class(
    buf: &mut Vec<u8>,
    obj: Value,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
) -> DumpResult {
    // Class ⇒ 'c', Module ⇒ 'm', payload is the
    // qualified name as a length-prefixed string.
    // CRuby raises TypeError on anonymous classes;
    // monoruby renders them as `#<Class:0x...>`,
    // which is not a constant path.
    let is_module = obj.ty() == Some(ObjTy::MODULE);
    let class_id = obj.as_class_id();
    let class_name = globals.get_class_name(class_id);
    if class_name.starts_with("#<") {
        return Err(boxed_type_err(format!(
            "can't dump anonymous {} {}",
            if is_module { "module" } else { "class" },
            class_name
        )));
    }
    let tag = if is_module { b'm' } else { b'c' };
    let name_bytes = class_name.as_bytes();
    // A name with non-ASCII (UTF-8) bytes is wrapped in
    // an 'I' block recording its encoding, like a
    // String/Symbol.
    let ascii = name_bytes.is_ascii();
    if !ascii {
        buf.push(b'I');
    }
    buf.push(tag);
    marshal_write_fixnum(buf, name_bytes.len() as i32);
    buf.extend_from_slice(name_bytes);
    if !ascii {
        marshal_write_fixnum(buf, 1);
        marshal_write_symbol(buf, IdentId::get_id("E"), symbols);
        buf.push(b'T'); // class names are UTF-8
    }
    Ok(())
}

/// A Range, as the object CRuby writes for it.
#[inline(never)]
fn marshal_dump_range(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    // Serialize Range as a generic 'o' object with the
    // three ivars CRuby uses, in CRuby's order:
    // :excl, :begin, :end. An anonymous Range subclass
    // cannot be dumped.
    let range_class = obj.get_real_class_name(&globals.store);
    if range_class.starts_with("#<") {
        return Err(boxed_type_err(format!(
            "can't dump anonymous class {}",
            range_class
        )));
    }
    let range = obj.as_range();
    let begin = range.start();
    let end = range.end();
    let excl = range.exclude_end();
    buf.push(b'o');
    marshal_write_symbol(buf, IdentId::get_id("Range"), symbols);
    marshal_write_fixnum(buf, 3);
    marshal_write_symbol(buf, IdentId::get_id("excl"), symbols);
    buf.push(if excl { b'T' } else { b'F' });
    marshal_write_symbol(buf, IdentId::get_id("begin"), symbols);
    marshal_dump_value(buf, begin, vm, globals, symbols, objects, limit)?;
    marshal_write_symbol(buf, IdentId::get_id("end"), symbols);
    marshal_dump_value(buf, end, vm, globals, symbols, objects, limit)?;
    Ok(())
}

/// `I`, `e` and `C` wrappers, `{` (or `}` with a default value) and the
/// size of a Hash.
#[inline(never)]
fn marshal_hash_head(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    body: &mut ContainerBody,
) -> DumpResult {
    // Snapshot the pairs (each key followed by its
    // value) to avoid holding a borrow into the live
    // hash across re-entrant user code.
    let (pairs, default, cbi, has_proc): (
        Vec<Value>,
        Option<Value>,
        bool,
        bool,
    ) = {
        let inner = obj.as_hashmap_inner();
        let mut pairs = Vec::with_capacity(inner.len() * 2);
        for (k, v) in inner.iter() {
            pairs.push(k);
            pairs.push(v);
        }
        (
            pairs,
            inner.default_value(),
            inner.is_compare_by_identity(),
            inner.defalut_proc().is_some(),
        )
    };
    // A default *proc* has no wire form — CRuby's
    // `w_object` refuses the hash outright.
    if has_proc {
        return Err(boxed_type_err(
            "can't dump hash with default proc",
        ));
    }
    // User code run while dumping may remove the
    // pairs from the live hash: they are held.
    let pairs = Snapshot::hold(vm, pairs);
    if let Some(d) = default {
        marshal_hold(vm, d);
    }
    let ivars = marshal_ivars(vm, globals, obj);
    let has_ivars = !ivars.is_empty();
    if has_ivars {
        buf.push(b'I');
    }
    marshal_write_extended_and_class(
        buf, globals, obj, HASH_CLASS, symbols,
    )?;
    // A compare_by_identity hash is marked by a
    // `C :Hash` wrapper (nested inside the subclass
    // wrapper, if any).
    if cbi {
        buf.push(b'C');
        marshal_write_symbol(buf, IdentId::get_id("Hash"), symbols);
    }
    // A hash with a default *value* uses the '}' tag
    // (the default is written after the pairs); a plain
    // hash uses '{'.
    buf.push(if default.is_some() { b'}' } else { b'{' });
    marshal_write_fixnum(buf, (pairs.len() / 2) as i32);
    body.vals = pairs;
    body.default = default;
    body.ivars = ivars;
    Ok(())
}

/// The body of a plain object: `o`, its class, its instance variables.
///
/// What precedes the instance variables is written by
/// `marshal_object_head`, whose locals are gone by the time the values
/// are written: this frame stays on the machine stack for them, once
/// per nesting level of the data.
#[inline(never)]
fn marshal_dump_object(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    let ivars = marshal_object_head(buf, obj, vm, globals, symbols)?;
    for (name, val) in ivars {
        marshal_write_symbol(buf, name, symbols);
        marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
    }
    Ok(())
}

/// `e` wrappers, `o`, the class and the number of instance variables of
/// a plain object; the instance variables to write, held.
#[inline(never)]
fn marshal_object_head(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
) -> DumpResult<Vec<(IdentId, Value)>> {
    // User-defined object with instance variables: 'o'
    // tag. The class is carried by the tag's symbol
    // (real class, skipping the singleton), and any
    // `extend`ed modules become 'e' wrappers.
    // A singleton class carrying methods or ivars of its
    // own cannot be dumped.
    // `ENV`: in CRuby a T_DATA of class Object with
    // no `_dump_data`, which is refused before its
    // singleton class is looked at (#2013).
    if globals
        .store
        .get_ivar(obj, IdentId::get_id("/__env"))
        .is_some()
    {
        return Err(boxed_type_err(
            "no _dump_data is defined for class Object",
        ));
    }
    marshal_check_singleton(globals, obj)?;
    let class_name = obj.get_real_class_name(&globals.store);
    // An object CRuby backs with a C struct that has
    // no `_dump_data` (`Dir`, `File::Stat`, …): its
    // state is in hidden slots here, and there is
    // nothing to write.
    if has_no_dump_data(&globals.store, obj) {
        return Err(boxed_type_err(format!(
            "no _dump_data is defined for class {class_name}"
        )));
    }
    if class_name.starts_with("#<") {
        return Err(boxed_type_err(format!(
            "can't dump anonymous class {}",
            class_name
        )));
    }
    let class_name_id = IdentId::get_id(&class_name);
    let mut ivars = marshal_ivars(vm, globals, obj);
    // The fields CRuby keeps under names without an
    // `@` come first.
    if has_object_fields(&class_name) {
        let fields: Vec<_> = object_fields(&class_name)
            .filter_map(|(wire, slot)| {
                let val =
                    globals.store.get_ivar(obj, IdentId::get_id(slot))?;
                Some((IdentId::get_id(wire), val))
            })
            .collect();
        for &(_, val) in &fields {
            marshal_hold(vm, val);
        }
        ivars.splice(0..0, fields);
    }
    for m in marshal_extended_modules(globals, obj) {
        let name = globals.get_class_name(m);
        if name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {}",
                name
            )));
        }
        buf.push(b'e');
        marshal_write_symbol(buf, IdentId::get_id(&name), symbols);
    }
    buf.push(b'o');
    marshal_write_symbol(buf, class_name_id, symbols);
    marshal_write_fixnum(buf, ivars.len() as i32);
    Ok(ivars)
}

/// The body of a Struct: `S`, its class, the members (see
/// `marshal_dump_object` for the two steps).
#[inline(never)]
fn marshal_dump_struct(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    let (names, ivars) = marshal_struct_head(buf, obj, vm, globals, symbols)?;
    let inner = obj.as_struct();
    for (i, sym) in names.into_iter().enumerate() {
        marshal_write_symbol(buf, sym, symbols);
        let val = inner.try_get(i).unwrap_or(Value::nil());
        marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
    }
    if !ivars.is_empty() {
        marshal_write_ivar_block(buf, &ivars, vm, globals, symbols, objects, limit)?;
    }
    Ok(())
}

/// `I` and `e` wrappers, `S`, the class and the number of members of a
/// Struct; the names of the members, and its instance variables, held.
#[inline(never)]
fn marshal_struct_head(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
) -> DumpResult<(Vec<IdentId>, Vec<(IdentId, Value)>)> {
    // Struct subclass instance: 'S' tag, wrapped in 'I'
    // when it carries user ivars and preceded by 'e'
    // wrappers for any extended modules.
    // Format: symbol(class_name) + member_count +
    //         (member_sym + value)*
    let real = obj.real_class(&globals.store);
    let class_name = globals.get_class_name(real.id());
    // CRuby raises TypeError on anonymous classes;
    // `get_class_name` renders anonymous classes
    // as `#<Class:0x...>`, which is not a valid
    // constant path.
    if class_name.starts_with("#<") {
        return Err(boxed_type_err(format!(
            "can't dump anonymous class {class_name}"
        )));
    }
    let class_name_id = IdentId::get_id(&class_name);
    // SAFETY: STRUCT-typed values are only produced
    // via `Struct.new` (which stores `/members` on
    // the class or an ancestor); CRuby blocks
    // Ruby-level mutation of `/`-prefixed ivars
    // (`NameError`), so some ancestor in the chain
    // is guaranteed to carry the members array of
    // Symbols.
    let members = lookup_struct_members(globals, real).unwrap();
    let ivars = marshal_ivars(vm, globals, obj);
    let has_ivars = !ivars.is_empty();
    if has_ivars {
        buf.push(b'I');
    }
    for m in marshal_extended_modules(globals, obj) {
        let name = globals.get_class_name(m);
        if name.starts_with("#<") {
            return Err(boxed_type_err(format!(
                "can't dump anonymous class {}",
                name
            )));
        }
        buf.push(b'e');
        marshal_write_symbol(buf, IdentId::get_id(&name), symbols);
    }
    buf.push(b'S');
    marshal_write_symbol(buf, class_name_id, symbols);
    // The names are read out first. The members Array
    // is a Ruby object (`ObjectSpace.each_object`
    // finds it), and Ruby run by a member's dump may
    // grow it, moving the buffer an iterator would
    // still be reading. Symbols need no rooting.
    let names: Vec<IdentId> =
        members.iter().map(|m| m.try_symbol().unwrap()).collect();
    marshal_write_fixnum(buf, names.len() as i32);
    Ok((names, ivars))
}

/// The body of a Regexp: `/`, the source, the option byte.
#[inline(never)]
fn marshal_dump_regexp(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    // Regexp: 'I' + optional 'e'/'C' wrappers + '/' +
    // int(len) + source + option byte, then an ivar
    // block carrying the encoding ivar plus any user
    // ivars. A Regexp always needs the 'I' wrapper.
    let re = obj.as_regexp_inner();
    let src = re.source_bytes().to_vec();
    // CRuby's dump byte uses the Ruby-level option
    // bits: i=1, x=2, m=4, FIXEDENCODING=0x10,
    // NOENCODING=0x20 — which `option()` already
    // reports (onigmo's i/x/m happen to share those
    // low bits). Mask off any internal-only bits.
    let opt = (re.option() & 0x37) as u8;
    let enc = re.declared_encoding();
    let ivars = marshal_ivars(vm, globals, obj);
    // As for a String, a BINARY source carries no
    // encoding ivar — and with no user ivars either,
    // no `I` wrapper at all.
    let has_enc_ivar = enc != Encoding::Ascii8;
    let ivar_count = has_enc_ivar as usize + ivars.len();
    let has_i = ivar_count > 0;
    if has_i {
        buf.push(b'I');
    }
    marshal_write_extended_and_class(
        buf, globals, obj, REGEXP_CLASS, symbols,
    )?;
    buf.push(b'/');
    marshal_write_fixnum(buf, src.len() as i32);
    buf.extend_from_slice(&src);
    buf.push(opt);
    if has_i {
        marshal_write_fixnum(buf, ivar_count as i32);
        if has_enc_ivar {
            marshal_write_encoding_ivar_pair(buf, enc, symbols);
        }
        for (name, val) in ivars {
            marshal_write_symbol(buf, name, symbols);
            marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
        }
    }
    Ok(())
}

/// The body of an exception: an `o` whose first instance variables are
/// `mesg` and `bt`.
#[inline(never)]
fn marshal_dump_exception(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> DumpResult {
    // Exception: generic 'o' object whose first two
    // ivars are the special `:mesg` (message, or nil
    // when it was never given) and `:bt` (backtrace,
    // nil unless set), followed by any user ivars.
    let class_name = obj.get_real_class_name(&globals.store);
    if class_name.starts_with("#<") {
        return Err(boxed_type_err(format!(
            "can't dump anonymous class {}",
            class_name
        )));
    }
    let class_name_id = IdentId::get_id(&class_name);
    // Whether a message was ever given. CRuby stores
    // nil in `:mesg` until one is, and an exception
    // that still carries its deferred default has not
    // been given one.
    let msg_unset = obj
        .is_exception()
        .is_some_and(|e| e.default_message_class.is_some());
    // A NameError / NoMethodError the interpreter
    // raised keeps its message as a
    // `NameError::message`, which goes out through its
    // `_dump` (#2013).
    let name_err_mesg = !msg_unset
        && obj.is_exception().is_some_and(|e| !e.given_message)
        && obj.is_kind_of(&globals.store, NAME_ERROR_CLASS);
    // The fields of the builtin exceptions, under the
    // names CRuby dumps them by.
    let real_class = obj.real_class(&globals.store);
    // An exception `allocate` made and no `initialize`
    // reached (CRuby's `exc_init`) has no `mesg` and,
    // until it is raised, no `bt`; nor the fields an
    // `initialize` would have stored (#2013).
    let uninit = obj.exception_is_uninitialized();
    let mut fields: Vec<_> = exception_fields_of(&globals.store, real_class)
        .filter_map(|f| {
            let val = match globals.store.get_ivar(obj, IdentId::get_id(f.slot))
            {
                Some(val) => val,
                None if uninit => return None,
                None => match f.unset {
                    UnsetField::Skip => return None,
                    UnsetField::Nil => Value::nil(),
                    UnsetField::False => Value::bool(false),
                    UnsetField::Zero => Value::integer(0),
                },
            };
            Some((IdentId::get_id(f.wire), val))
        })
        .collect();
    // `#cause` is kept in the internal `/cause` slot,
    // which `get_ivars` hides; CRuby dumps it as a
    // plain `:cause` field, and only when set.
    let cause = globals
        .store
        .get_ivar(obj, IdentId::get_id("/cause"))
        .filter(|v| !v.is_nil());
    // The message is read here, with the flags above.
    // A `#backtrace` that initializes the exception
    // again could otherwise contradict them: a
    // NameError::message must be a String. It is the
    // message's *own* bytes and encoding, not a UTF-8
    // rebuild of its text: CRuby dumps a BINARY
    // message as a bare string, and a UTF-8 one
    // wrapped in `I…:E`.
    let mesg = (!uninit && !msg_unset)
        .then(|| super::exception::mesg_value(&globals.store, obj));
    // `#backtrace` below runs Ruby, which may
    // initialize the exception again and so replace
    // these on it: they stay on the temp stack, or a
    // collection there frees them.
    for &(_, val) in &fields {
        marshal_hold(vm, val);
    }
    for val in cause.into_iter().chain(mesg) {
        marshal_hold(vm, val);
    }
    // #backtrace returns nil for a never-raised
    // exception, else an array of location strings —
    // a fresh one, from a `#backtrace` of the
    // program's. It is written after the message,
    // which can run Ruby, so it stays on the temp
    // stack.
    let bt = vm.invoke_method_inner(
        globals,
        IdentId::get_id("backtrace"),
        obj,
        &[],
        None,
        None,
    )?;
    marshal_hold(vm, bt);
    // `bt_locations`: a raised exception dumps the
    // backtrace its raise captured under this name
    // too — a link to `bt` unless `set_backtrace`
    // has replaced that one since.
    let captured = obj
        .is_exception()
        .map(|e| e.trace_location(&globals.store))
        .unwrap_or_default();
    let bt_is_captured = !captured.is_empty()
        && bt.try_array_ty().is_some_and(|ary| {
            ary.len() == captured.len()
                && ary.iter().zip(captured.iter()).all(|(v, s)| {
                    v.is_rstring_inner()
                        .is_some_and(|v| v.as_bytes() == s.as_bytes())
                })
        });
    let has_locations = !captured.is_empty();
    // The program's instance variables, and what a load
    // kept without an accessor (under their wire
    // names). CRuby writes ivars in the order they were
    // set, and a raise sets `bt_locations`: those set
    // after the first raise go after it (#2013). One
    // never raised keeps a loaded `bt_locations` last,
    // where `exception_loader` set it.
    let at_raise = obj.is_exception().and_then(|e| e.ivars_at_raise);
    let bt_locations = IdentId::get_id("bt_locations");
    let mut loaded_locations = None;
    let mut user_ivars = vec![];
    let mut late_ivars = vec![];
    let rval = obj.rvalue();
    for (name, id, val) in globals.store.ordered_ivars(rval) {
        let wire = if !name.is_hidden_ivar() {
            name
        } else if let Some(wire) =
            name.get_name().strip_prefix(EXTRA_FIELD_PREFIX)
        {
            IdentId::get_id(wire)
        } else {
            continue;
        };
        if wire == bt_locations {
            if !has_locations {
                loaded_locations = Some((wire, val));
            }
        } else if at_raise.is_some_and(|bits| bits & ivar_slot_bit(id) == 0) {
            late_ivars.push((wire, val));
        } else {
            user_ivars.push((wire, val));
        }
    }
    let (early_locations, loaded_locations) = if at_raise.is_some() {
        (loaded_locations, None)
    } else {
        (None, loaded_locations)
    };
    // Writing one of these can run Ruby, which may
    // remove or replace the rest on the exception:
    // they stay on the temp stack, as the fields do.
    for &(_, val) in user_ivars
        .iter()
        .chain(&late_ivars)
        .chain(&early_locations)
        .chain(&loaded_locations)
    {
        marshal_hold(vm, val);
    }
    // `KeyError.new(msg, receiver:, key:)` sets the
    // receiver first, the VM's own KeyError the key:
    // CRuby dumps them in the order they were set.
    if obj.exception_receiver_first()
        && let [(k, _), (r, _), ..] = fields[..]
        && k == IdentId::get_id("key")
        && r == IdentId::get_id("receiver")
    {
        fields.swap(0, 1);
    }
    let write_mesg = !uninit;
    let write_bt = !uninit || has_locations;
    buf.push(b'o');
    marshal_write_symbol(buf, class_name_id, symbols);
    marshal_write_fixnum(
        buf,
        (usize::from(write_mesg)
            + usize::from(write_bt)
            + fields.len()
            + user_ivars.len()
            + late_ivars.len()
            + usize::from(cause.is_some())
            + usize::from(has_locations)
            + usize::from(early_locations.is_some())
            + usize::from(loaded_locations.is_some()))
            as i32,
    );
    // :mesg — CRuby stores nil until a message is
    // explicitly given.
    if write_mesg {
        marshal_write_symbol(buf, IdentId::get_id("mesg"), symbols);
        match mesg {
            None => buf.push(b'0'), // nil
            Some(msg_val) if name_err_mesg => {
                marshal_write_name_err_mesg(buf, msg_val, vm, symbols, objects);
            }
            Some(msg_val) => marshal_dump_value(
                buf, msg_val, vm, globals, symbols, objects, limit,
            )?,
        }
    }
    // :bt
    if write_bt {
        marshal_write_symbol(buf, IdentId::get_id("bt"), symbols);
        marshal_dump_value(buf, bt, vm, globals, symbols, objects, limit)?;
    }
    for (name, val) in fields.into_iter().chain(user_ivars) {
        marshal_write_symbol(buf, name, symbols);
        marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
    }
    // :cause
    if let Some(cause) = cause {
        marshal_write_symbol(buf, IdentId::get_id("cause"), symbols);
        marshal_dump_value(buf, cause, vm, globals, symbols, objects, limit)?;
    }
    if has_locations {
        marshal_write_symbol(buf, IdentId::get_id("bt_locations"), symbols);
        // Built here, where nothing can collect it
        // before it is written.
        let locations = if bt_is_captured {
            bt
        } else {
            Value::array_from_iter(
                captured.iter().map(|s| Value::string_from_str(s)),
            )
        };
        marshal_dump_value(
            buf, locations, vm, globals, symbols, objects, limit,
        )?;
    }
    for (name, val) in early_locations
        .into_iter()
        .chain(late_ivars)
        .chain(loaded_locations)
    {
        marshal_write_symbol(buf, name, symbols);
        marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
    }
    Ok(())
}


#[cfg(test)]
mod tests;
