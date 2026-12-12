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
    globals.define_builtin(klass, builtin("dump", dump, 1).max(3).module_function());
    // CRuby: Marshal.load(source, proc=nil). The optional proc is
    // called once per loaded value during traversal; ignored here
    // because the spec set that depends on the arity passes nil
    // anyway, and surfacing a more useful error later is safer than
    // an arity refusal up front.
    // CRuby: Marshal.load(source, proc = nil, freeze: false). With
    // `freeze: true`, every reconstructed object (except classes and
    // modules) is frozen in place, deeply.
    let load_fid = globals.define_builtin(
        klass,
        builtin("load", load, 1)
            .max(2)
            .kw(&["freeze"])
            .module_function(),
    );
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
fn dump(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let obj = lfp.arg(0);
    // Classify args 1 and 2 into (port, _level). A two-arg call with
    // an Integer second arg is the "(obj, level)" form, NOT a port.
    let (port, level) = match (lfp.try_arg(1), lfp.try_arg(2)) {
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
fn load(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let source = lfp.arg(0);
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
    let freeze = lfp.try_arg(2).is_some_and(|v| v.as_bool());
    // CRuby's Marshal.load(src, proc): the proc is called with *each*
    // reconstructed value as it is read (children before their parent),
    // and its return value replaces that value in the parent. Threaded
    // through the reader so every sub-object is visited.
    let proc = lfp.try_arg(1).and_then(|v| v.is_proc());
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
        cursor.read_value(vm, globals)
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
        }
    }

    fn read_byte(&mut self) -> Result<u8> {
        if self.pos >= self.data.len() {
            return Err(MonorubyErr::argumenterr("marshal data too short"));
        }
        let b = self.data[self.pos];
        self.pos += 1;
        Ok(b)
    }

    #[inline]
    fn read_bytes(&mut self, n: usize) -> Result<&'a [u8]> {
        if self.pos + n > self.data.len() {
            return Err(MonorubyErr::argumenterr("marshal data too short"));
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
    fn read_fixnum(&mut self) -> Result<i32> {
        let b = self.read_byte()? as i8;
        if b == 0 {
            return Ok(0);
        }
        if b > 0 {
            if b <= 4 {
                // 1..4 positive bytes follow
                let nbytes = b as usize;
                let bytes = self.read_bytes(nbytes)?;
                let mut result: u32 = 0;
                for i in 0..nbytes {
                    result |= (bytes[i] as u32) << (i * 8);
                }
                Ok(result as i32)
            } else {
                // small positive: b - 5
                Ok(b as i32 - 5)
            }
        } else {
            // b < 0
            if b >= -4 {
                // -1..-4: negative multi-byte
                let nbytes = (-b) as usize;
                let bytes = self.read_bytes(nbytes)?;
                let mut result: u32 = 0xffffffff;
                for i in 0..nbytes {
                    // Clear byte position and set from data
                    result &= !(0xff << (i * 8));
                    result |= (bytes[i] as u32) << (i * 8);
                }
                Ok(result as i32)
            } else {
                // small negative: b + 5
                Ok(b as i32 + 5)
            }
        }
    }

    /// Read a symbol (type ':') and register it in the symbol table.
    fn read_new_symbol(&mut self) -> Result<IdentId> {
        let len = self.read_fixnum()? as usize;
        let bytes = self.read_bytes(len)?.to_vec();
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
    fn read_symbol(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<IdentId> {
        let tag = self.read_byte()?;
        match tag {
            b':' => self.read_new_symbol(),
            b';' => {
                let idx = self.read_fixnum()? as usize;
                self.symbols.get(idx).copied().ok_or_else(|| {
                    MonorubyErr::argumenterr(format!(
                        "bad symbol reference in marshal data: {}",
                        idx
                    ))
                })
            }
            b'I' => {
                // Encoding-wrapped symbol: reuse the 'I' reader, which
                // interns the symbol and registers its symlink slot.
                self.pos -= 1;
                let v = self.read_value_inner(vm, globals)?;
                v.try_symbol()
                    .ok_or_else(|| MonorubyErr::argumenterr("expected symbol in marshal data"))
            }
            _ => Err(MonorubyErr::argumenterr(format!(
                "dump format error for symbol(0x{:x})",
                tag
            ))),
        }
    }

    /// Read and return the next marshalled value.
    fn read_value(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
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
        if is_symlink || (is_objlink && self.user_protocol_slots.contains(&self.last_link_slot)) {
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
    #[inline]
    fn fire_proc(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        value: Value,
    ) -> Result<Value> {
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

    fn read_value_inner(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let tag = self.read_byte()?;
        // Only the object an `'e'` wrapper directly encloses sees its
        // modules; anything nested inside that object does not.
        let extended = std::mem::replace(&mut self.extmod_armed, false);
        match tag {
            b'0' => Ok(Value::nil()),
            b'T' => Ok(Value::bool(true)),
            b'F' => Ok(Value::bool(false)),
            b'i' => {
                let n = self.read_fixnum()?;
                Ok(Value::integer(n as i64))
            }
            b'l' => self.read_bignum(),
            b'f' => self.read_float(),
            b':' => {
                let id = self.read_new_symbol()?;
                Ok(Value::symbol(id))
            }
            b';' => {
                let idx = self.read_fixnum()? as usize;
                let id = self.symbols.get(idx).copied().ok_or_else(|| {
                    MonorubyErr::argumenterr(format!(
                        "bad symbol reference in marshal data: {}",
                        idx
                    ))
                })?;
                Ok(Value::symbol(id))
            }
            b'"' => self.read_raw_string(globals, Encoding::Ascii8),
            b'I' => self.read_ivar_wrapped(vm, globals),
            b'[' => self.read_array(vm, globals),
            b'{' => self.read_hash(vm, globals),
            b'}' => self.read_hash_default(vm, globals),
            b'@' => {
                // Object reference
                let idx = self.read_fixnum()? as usize;
                self.last_link_slot = idx;
                self.objects.get(idx).copied().ok_or_else(|| {
                    MonorubyErr::argumenterr(format!(
                        "bad object reference in marshal data: {}",
                        idx
                    ))
                })
            }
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
            b'c' => self.read_class_ref(globals),
            // 'm' (TYPE_MODULE) — same shape as 'c' but the constant
            // must resolve to a *module*. (Class ⇒ TypeError.)
            b'm' => self.read_module_ref(globals),
            // 'M' (TYPE_MODULE_OLD) — legacy tag that accepts either
            // a class or a module (Ruby 1.8 wrote this for both).
            b'M' => self.read_class_or_module_ref(globals),
            _ => Err(MonorubyErr::argumenterr(format!(
                "dump format error(0x{tag:x})"
            ))),
        }
    }

    /// Read a Bignum value.
    /// Format: sign_byte('+'/'-') + marshal_int(word_count) + LE 16-bit words
    fn read_bignum(&mut self) -> Result<Value> {
        let sign_byte = self.read_byte()?;
        let word_count = self.read_fixnum()? as usize;
        let byte_count = word_count * 2;
        let bytes = self.read_bytes(byte_count)?;
        let sign = if sign_byte == b'-' {
            num::bigint::Sign::Minus
        } else {
            num::bigint::Sign::Plus
        };
        let n = BigInt::from_bytes_le(sign, bytes);
        let val = Value::bigint(n);
        self.objects.push(val);
        Ok(val)
    }

    /// Read a Float value.
    /// Format: marshal_int(string_length) + string_bytes
    fn read_float(&mut self) -> Result<Value> {
        let len = self.read_fixnum()? as usize;
        let bytes = self.read_bytes(len)?;
        // CRuby's float payload is a NUL-terminated decimal string; any
        // bytes after the first '\0' are a legacy mantissa extension
        // (raw, non-UTF-8) used for exact reconstruction. We parse the
        // textual prefix, which reproduces the value to full precision.
        let text = match bytes.iter().position(|&b| b == 0) {
            Some(nul) => &bytes[..nul],
            None => bytes,
        };
        let s = std::str::from_utf8(text)
            .map_err(|_| MonorubyErr::argumenterr("invalid float encoding in marshal data"))?;
        let f = match s {
            "inf" => f64::INFINITY,
            "-inf" => f64::NEG_INFINITY,
            "nan" => f64::NAN,
            "-0" => -0.0_f64,
            "0" => 0.0_f64,
            _ => s.parse::<f64>().map_err(|_| {
                MonorubyErr::argumenterr(format!("invalid float value in marshal data: {}", s))
            })?,
        };
        let val = Value::float(f);
        self.objects.push(val);
        Ok(val)
    }

    /// Read a raw string (after the '"' tag has already been consumed).
    /// Format: marshal_int(length) + bytes
    fn read_raw_string(&mut self, globals: &mut Globals, encoding: Encoding) -> Result<Value> {
        let len = self.read_fixnum()? as usize;
        let bytes = self.read_bytes(len)?;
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
    #[inline]
    fn read_ivar_wrapped(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let inner_tag = self.read_byte()?;
        match inner_tag {
            b'"' => {
                // String with instance variables (encoding + optional
                // user ivars).
                let len = self.read_fixnum()? as usize;
                let bytes = self.read_bytes(len)?.to_vec();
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
                for (sym, ivar_val) in user_ivars {
                    globals.set_ivar(val, sym, ivar_val)?;
                }
                Ok(val)
            }
            b'/' => {
                // Regexp with its encoding ivar (and any user ivars).
                // The source's declared encoding only arrives with those
                // ivars, so the pattern is built once they are read —
                // behind a reserved slot, as for a String.
                let len = self.read_fixnum()? as usize;
                let bytes = self.read_bytes(len)?.to_vec();
                let opt_byte = self.read_byte()? as u32;
                let idx = self.objects.len();
                self.objects.push(Value::nil());
                let (encoding, user_ivars) = self.read_encoding_ivars(vm, globals)?;
                let val = build_marshal_regexp(&bytes, opt_byte, encoding)?;
                self.objects[idx] = val;
                for (sym, ivar_val) in user_ivars {
                    globals.set_ivar(val, sym, ivar_val)?;
                }
                Ok(val)
            }
            b':' => {
                // Encoding-wrapped new symbol ('I' + ':'): the name bytes
                // are interned under the encoding recorded by the ivar.
                // Reserve the symlink slot before reading the encoding
                // symbol so the two land in the same order they were
                // written.
                let len = self.read_fixnum()? as usize;
                let bytes = self.read_bytes(len)?.to_vec();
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
                        return Err(MonorubyErr::argumenterr(format!(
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
                let len = self.read_fixnum()? as usize;
                let bytes = self.read_bytes(len)?.to_vec();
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
                                if let Some(off) = val.try_fixnum() {
                                    crate::builtins::time::time_reinterpret_offset(
                                        result, off as i32,
                                    );
                                }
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
                } else {
                    for (sym, val) in user_ivars {
                        globals.set_ivar(result, sym, val)?;
                    }
                }
                Ok(result)
            }
            _ => {
                // Other I-wrapped types: an Array / Hash / object with
                // user instance variables, or a Regexp carrying its
                // encoding ivar. Read the payload with the non-freezing
                // inner reader so the ivars can be applied before the
                // outer `read_value` freezes the whole thing (under
                // `freeze: true`).
                self.pos -= 1;
                let val = self.read_value_inner(vm, globals)?;
                let ivar_count = self.read_fixnum()? as usize;
                for _ in 0..ivar_count {
                    let sym = self.read_symbol(vm, globals)?;
                    let ivar_val = self.read_value(vm, globals)?;
                    // `:E` / `:encoding` describe the payload's encoding
                    // (already applied when the value was built); every
                    // other symbol is a real user instance variable.
                    let name = sym.get_name();
                    if name != "E" && name != "encoding" {
                        globals.set_ivar(val, sym, ivar_val)?;
                    }
                }
                Ok(val)
            }
        }
    }

    /// Read an Array.
    /// Format: marshal_int(length) + elements
    fn read_array(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let len = self.read_fixnum()? as usize;
        // Create the array up-front and register it so a self-reference
        // encountered while reading the elements links back to this very
        // object (CRuby resolves cyclic arrays this way).
        let arr = Value::array_from_vec(Vec::with_capacity(len));
        self.objects.push(arr);
        self.building.insert(arr.id());
        let mut array = arr.as_array();
        for _ in 0..len {
            let val = self.read_value(vm, globals)?;
            array.push(val);
        }
        self.building.remove(&arr.id());
        Ok(arr)
    }

    /// Read a Hash.
    /// Format: marshal_int(length) + (key + value) pairs, and — for the
    /// `'}'` (default-value) tag — a trailing default value.
    fn read_hash(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        self.read_hash_inner(vm, globals, false)
    }

    /// Read a Hash carrying a default value (`'}'` tag).
    fn read_hash_default(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        self.read_hash_inner(vm, globals, true)
    }

    fn read_hash_inner(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        has_default: bool,
    ) -> Result<Value> {
        let len = self.read_fixnum()? as usize;
        // Create the hash up-front and register it so a self-reference in
        // a key or value links back to this object (cyclic hashes).
        let hash = Value::hash(RubyMap::default());
        self.objects.push(hash);
        self.building.insert(hash.id());
        let mut map = hash.as_hash();
        if std::mem::take(&mut self.identity_hash_next) {
            map.compare_by_identity(vm, globals)?;
        }
        for _ in 0..len {
            let key = self.read_value(vm, globals)?;
            let val = self.read_value(vm, globals)?;
            map.aset(key, val, vm, globals)?;
        }
        self.building.remove(&hash.id());
        if has_default {
            let default = self.read_value(vm, globals)?;
            map.set_defalut_value(default, vm, globals)?;
        }
        Ok(hash)
    }

    /// Read a user-defined object ('o' tag).
    /// Format: symbol(class_name) + marshal_int(ivar_count) + (symbol + value) pairs
    ///
    /// We create a generic object with instance variables stored as a Hash.
    fn read_user_object(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let ivar_count = self.read_fixnum()? as usize;
        // Reserve an object slot
        let obj_idx = self.objects.len();
        self.objects.push(Value::nil());
        let class_name = class_sym.get_name();

        // Look up the class, walking a `::`-separated path so nested
        // classes (e.g. `MarshalSpec::Foo`) resolve correctly.
        let module = resolve_class(globals, &class_name)?;
        // Classes with a custom allocator have internal storage (e.g.
        // Range, Time, Exception). Creating a generic Value::object for
        // them would violate later invariants and cause native panics when
        // methods run. Flag them so we can reconstruct or raise.
        let native_class = !globals.store[module.id()]
            .alloc_func()
            .map(|f| f as *const () == crate::default_alloc_func as *const ())
            .unwrap_or(true);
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
        // Read instance variables.
        let mut ivars: Vec<(IdentId, Value)> = Vec::with_capacity(ivar_count);
        for _ in 0..ivar_count {
            let ivar_sym = self.read_symbol(vm, globals)?;
            let val = self.read_value(vm, globals)?;
            ivars.push((ivar_sym, val));
        }
        // Built-in classes with internal storage (e.g. Range, Exception)
        // can't be represented as generic 'o' objects; reconstruct the
        // real value from its ivars, or raise for the ones we can't.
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
                return Err(MonorubyErr::wrong_argument_type(globals, hash, "Hash"));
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
                )));
            }
            let mut set = obj.as_hash();
            set.replace_inner(hash.as_hashmap_inner().clone_inner());
            // `@hash` is dumped with CRuby's default of `false`; a Set
            // here has none.
            set.set_defalut_value(Value::nil(), vm, globals)?;
            obj
        } else if native_class {
            return Err(MonorubyErr::argumenterr(format!(
                "can't load instance of {} from generic marshal object",
                class_name
            )));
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
    fn read_user_marshal(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let len = self.read_fixnum()? as usize;
        let bytes = self.read_bytes(len)?.to_vec();
        self.finish_user_marshal(vm, globals, class_sym, &bytes, Encoding::Ascii8)
    }

    /// Resolve the `'u'` payload's class, hand the payload string to its
    /// `_load` class method in the given encoding, and register the
    /// result for `'@'` back-references. Shared by the bare `'u'` reader
    /// and the `'I' 'u'` (encoding-wrapped) path.
    fn finish_user_marshal(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        class_sym: IdentId,
        bytes: &[u8],
        encoding: Encoding,
    ) -> Result<Value> {
        // Hand the payload string to `_load` in its recorded encoding.
        let payload = Value::string_from_inner(RStringInner::from_encoding(bytes, encoding));
        let class_name = class_sym.get_name();
        // A NameError's deferred message (CRuby's `NameError::message`,
        // a class no Ruby code can name) loads as the String it was
        // dumped as, which is what its `_load` answers (#2013).
        if class_name == "NameError::message" {
            self.user_protocol_slots.insert(self.objects.len());
            self.objects.push(payload);
            return Ok(payload);
        }
        let module = resolve_class(globals, &class_name)?;
        let load_id = IdentId::get_id("_load");
        let mut result =
            vm.invoke_method_inner(globals, load_id, module.as_val(), &[payload], None, None)?;
        // `Encoding._load` hands the name back; the encoding it names is
        // looked up here, as CRuby's compat loader does, so an unknown
        // name is the same ArgumentError `Encoding.find` raises.
        if module.id() == super::encoding::encoding_class(globals)
            && let Some(name) = result.is_str()
        {
            result = super::encoding::find_encoding_object(globals, name).ok_or_else(|| {
                MonorubyErr::argumenterr(format!("unknown encoding name - {}", name))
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
    fn read_encoding_ivars(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> Result<(Encoding, Vec<(IdentId, Value)>)> {
        let ivar_count = self.read_fixnum()? as usize;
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
    fn read_usr_marshal(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        extended: bool,
    ) -> Result<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let class_name = class_sym.get_name();
        let module = resolve_class(globals, &class_name)?;
        // Rational / Complex dump via #marshal_dump but are immutable
        // numerics with no Ruby-level allocator or #marshal_load; rebuild
        // them through their Kernel constructor (`Rational(n, d)` /
        // `Complex(r, i)`) from the two-element payload array.
        if class_name == "Rational" || class_name == "Complex" {
            let idx = self.objects.len();
            self.user_protocol_slots.insert(idx);
            self.objects.push(Value::nil()); // reserve the link slot
            let value = self.read_value(vm, globals)?;
            let parts = value.try_array_ty().ok_or_else(|| {
                MonorubyErr::argumenterr(format!("dump format error for {}", class_name))
            })?;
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
        let value = self.read_value(vm, globals)?;
        // Drive `instance.marshal_load(value)`. The return value is
        // discarded; the spec checks the receiver's resulting state.
        let marshal_load_id = IdentId::get_id("marshal_load");
        vm.invoke_method_inner(globals, marshal_load_id, instance, &[value], None, None)?;
        Ok(instance)
    }

    /// Read a wrapped C-data object ('d' tag, TYPE_DATA).
    /// Format: `symbol(class_name) + inner-value`.
    /// On load CRuby allocates a fresh instance of the class and
    /// drives `instance._load_data(value)`. The class must define
    /// `_load_data`; otherwise CRuby raises `TypeError`.
    fn read_data(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let value = self.read_value(vm, globals)?;
        let class_name = class_sym.get_name();
        let module = resolve_class(globals, &class_name)?;
        // `_load_data` must be defined (CRuby raises TypeError with
        // this exact message when it is missing).
        let load_data_id = IdentId::get_id("_load_data");
        if globals
            .check_method_for_class(module.id(), load_data_id)
            .is_none()
        {
            return Err(MonorubyErr::typeerr(format!(
                "class {} needs to have instance method `_load_data'",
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
    fn read_user_class(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        // Read the base value without freezing it (under `freeze: true`)
        // so its class can still be swapped; the outer `read_value`
        // freezes the final wrapped result.
        let saved_no_intern = std::mem::replace(&mut self.no_intern, true);
        self.identity_hash_next = class_sym.get_name() == "Hash"
            && matches!(self.data.get(self.pos), Some(b'{' | b'}'));
        let inner = self.read_value_inner(vm, globals);
        self.no_intern = saved_no_intern;
        let mut inner = inner?;
        let class_name = class_sym.get_name();
        // The name is a qualified path, exactly as it is for every other
        // tag that names a class: walk the `::` segments rather than
        // asking `Object` for one constant of that whole spelling. A
        // nested subclass of a built-in — `ActiveSupport::SafeBuffer`,
        // the one Rails hands `Marshal.dump` for every cached template —
        // never resolved, so `Marshal.load` raised `undefined
        // class/module` on a dump monoruby had written itself.
        let module = resolve_class(globals, &class_name)?;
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
        // A Set shares a Hash's storage here but is no Hash: CRuby's
        // `T_SET` never matches a `T_HASH` payload.
        if !swappable || class_ty != payload_ty || module_inherits(module, SET_CLASS) {
            return Err(MonorubyErr::argumenterr("dump format error (user class)"));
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
    fn read_regexp(&mut self) -> Result<Value> {
        let len = self.read_fixnum()? as usize;
        let bytes = self.read_bytes(len)?.to_vec();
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
    fn read_extended(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let module_sym = self.read_symbol(vm, globals)?;
        let module_name = module_sym.get_name();
        let module = resolve_class_path(globals, &module_name)?;
        if module.as_val().is_class().is_some() {
            // CRuby: a Class here records a module prepended to the
            // object's own class; it must name that very class.
            let inner = self.read_value_inner(vm, globals)?;
            let class = inner.real_class(&globals.store);
            if class.id() != module.id() {
                return Err(MonorubyErr::argumenterr(format!(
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
    ) -> Result<()> {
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
    fn read_struct(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let class_sym = self.read_symbol(vm, globals)?;
        let member_count = self.read_fixnum()? as usize;
        // Reserve the object slot up front so any backrefs from member
        // values resolve to the (still-empty) instance.
        let obj_idx = self.objects.len();
        self.objects.push(Value::nil());

        let class_name = class_sym.get_name();
        let module = resolve_class(globals, &class_name)?;

        // The declared member list lives on the class (or an
        // ancestor — direct `class A < SomeStruct` subclasses
        // inherit `/members` from their `Struct.new`-produced
        // superclass). Walking the chain matches the existing
        // `Struct#get_members` lookup. Absence ⇒ not a Struct.
        // `rb_obj_alloc` comes first: a class with no allocator says so.
        if globals.store[module.id()].alloc_func().is_none() {
            return Err(MonorubyErr::typeerr(format!(
                "allocator undefined for {class_name}"
            )));
        }
        let members = lookup_struct_members(globals, module)
            .ok_or_else(|| MonorubyErr::typeerr(format!("class {} not a struct", class_name)))?;

        // CRuby's struct loader enforces that the marshalled member
        // names exactly match the class's declared members (same
        // order, same symbols). Mismatch → TypeError.
        if members.len() != member_count {
            return Err(MonorubyErr::typeerr(format!(
                "struct {} not compatible (struct size differs)",
                class_name
            )));
        }
        let class_id = module.id();
        let mut instance = Value::struct_object(class_id, member_count);
        // Register right away: the rooted link table keeps the fresh
        // instance alive across the member `read_value`s below.
        self.objects[obj_idx] = instance;
        for i in 0..member_count {
            let member_sym = self.read_symbol(vm, globals)?;
            let val = self.read_value(vm, globals)?;
            // SAFETY: `members` was populated by `Struct.new`, which
            // validates each entry is a Symbol; CRuby blocks Ruby-
            // level mutation of `/`-prefixed ivars (`NameError`), so
            // the slot is guaranteed to be `Value::symbol(...)`.
            let expected_sym = members.get(i).unwrap().try_symbol().unwrap();
            if expected_sym != member_sym {
                return Err(MonorubyErr::typeerr(format!(
                    "struct {} not compatible (:{} for :{})",
                    class_name,
                    member_sym.get_name(),
                    expected_sym.get_name(),
                )));
            }
            instance.set_struct_slot(i, val);
        }
        // A `Data` is a frozen value object, whatever `freeze:` says; a
        // `Struct` is not.
        if super::data_class::is_data_subclass(&globals.store, class_id) {
            instance.set_frozen();
        }
        self.objects[obj_idx] = instance;
        Ok(instance)
    }

    /// Read a 'c' (TYPE_CLASS) or 'm' (TYPE_MODULE) payload: a
    /// length-prefixed UTF-8 name string.
    fn read_class_or_module_name(&mut self) -> Result<String> {
        let len = self.read_fixnum()? as usize;
        let bytes = self.read_bytes(len)?;
        std::str::from_utf8(bytes)
            .map(|s| s.to_string())
            .map_err(|_| MonorubyErr::argumenterr("invalid class/module name in marshal data"))
    }

    /// Read a 'c' (TYPE_CLASS) reference. The payload names a class
    /// by its qualified path; the constant must exist and must be a
    /// class (not a module). Mirrors CRuby's `r_object0` TYPE_CLASS
    /// branch (`ArgumentError` on missing constant, `TypeError` if
    /// the resolved constant is a Module).
    fn read_class_ref(&mut self, globals: &mut Globals) -> Result<Value> {
        let name = self.read_class_or_module_name()?;
        let module = resolve_class_path(globals, &name)?;
        if module.as_val().ty() == Some(ObjTy::MODULE) {
            return Err(MonorubyErr::argumenterr(format!(
                "{} does not refer to class",
                name
            )));
        }
        let val = module.as_val();
        self.objects.push(val);
        Ok(val)
    }

    /// Read a 'm' (TYPE_MODULE) reference — mirror of `read_class_ref`
    /// but rejects Class with `TypeError`.
    fn read_module_ref(&mut self, globals: &mut Globals) -> Result<Value> {
        let name = self.read_class_or_module_name()?;
        let module = resolve_class_path(globals, &name)?;
        if module.as_val().ty() != Some(ObjTy::MODULE) {
            return Err(MonorubyErr::argumenterr(format!(
                "{} does not refer to module",
                name
            )));
        }
        let val = module.as_val();
        self.objects.push(val);
        Ok(val)
    }

    /// Read a 'M' (TYPE_MODULE_OLD) reference — legacy CRuby 1.8 tag
    /// that accepts either a class or a module.
    fn read_class_or_module_ref(&mut self, globals: &mut Globals) -> Result<Value> {
        let name = self.read_class_or_module_name()?;
        let module = resolve_class_path(globals, &name)?;
        let val = module.as_val();
        self.objects.push(val);
        Ok(val)
    }
}

/// Walk a `::`-separated constant path starting at `Object`
/// (`rb_path_to_class`): a segment that is not there is the
/// ArgumentError `undefined class/module …` (naming the path up to it),
/// and one that is no class or module the TypeError `… does not refer
/// to class/module`.
fn resolve_class_path(globals: &Globals, path: &str) -> Result<Module> {
    let mut current_class_id = OBJECT_CLASS;
    let mut last: Option<Module> = None;
    let mut end = 0;
    for segment in path.split("::") {
        end += if last.is_some() { 2 } else { 0 } + segment.len();
        let name = IdentId::get_id(segment);
        let val = globals
            .get_constant(current_class_id, name)
            .and_then(|s| s.loaded_value())
            .ok_or_else(|| {
                MonorubyErr::argumenterr(format!("undefined class/module {}", &path[..end]))
            })?;
        let module = val.is_class_or_module().ok_or_else(|| {
            MonorubyErr::typeerr(format!("{} does not refer to class/module", path))
        })?;
        current_class_id = module.id();
        last = Some(module);
    }
    last.ok_or_else(|| MonorubyErr::argumenterr(format!("undefined class/module {path}")))
}

/// `path2class`: [`resolve_class_path`], and a module where a class is
/// wanted is the ArgumentError `… does not refer to class`.
fn resolve_class(globals: &Globals, path: &str) -> Result<Module> {
    let module = resolve_class_path(globals, path)?;
    if module.as_val().ty() == Some(ObjTy::MODULE) {
        return Err(MonorubyErr::argumenterr(format!(
            "{path} does not refer to class"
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
) -> Result<()> {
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
fn marshal_check_singleton(globals: &Globals, obj: Value) -> Result<()> {
    if let Some(singleton) = globals.store.has_singleton(obj) {
        let has_methods = !globals.store.get_method_names(singleton.id()).is_empty();
        let has_ivars = !globals.get_ivars(singleton.as_val()).is_empty();
        if has_methods || has_ivars {
            return Err(MonorubyErr::typeerr("singleton can't be dumped"));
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
) -> Result<()> {
    for m in marshal_extended_modules(globals, obj) {
        let name = globals.get_class_name(m);
        if name.starts_with("#<") {
            return Err(MonorubyErr::typeerr(format!(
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
            return Err(MonorubyErr::typeerr(format!(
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
) -> Result<()> {
    marshal_check_singleton(globals, obj)?;
    let class_name = obj.get_real_class_name(&globals.store);
    if class_name.starts_with("#<") {
        return Err(MonorubyErr::typeerr(format!(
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
            return Err(MonorubyErr::typeerr(format!(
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
        return Err(MonorubyErr::argumenterr("exceed depth limit"));
    }
    for i in 0..members.len() {
        let member = members.get(i);
        marshal_dump_value(buf, member, vm, globals, symbols, objects, limit - 1)?;
        // The `true` each member maps to, and
        if limit == 1 {
            return Err(MonorubyErr::argumenterr("exceed depth limit"));
        }
        buf.push(b'T');
    }
    // the Hash's default: immediates, which are depth-checked as well.
    if limit == 1 {
        return Err(MonorubyErr::argumenterr("exceed depth limit"));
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
        onigmo_regex::OnigmoEncoding::UTF8,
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
) -> Result<bool> {
    let marshal_dump_id = IdentId::get_id("marshal_dump");
    let dump_id = IdentId::get_id("_dump");
    if globals.check_method(obj, marshal_dump_id).is_some() {
        // Use the *real* class (skipping any singleton/iclass) so an
        // extended object reports e.g. `UserDefined`, matching Ruby-level
        // `#class`, not `#<Class:#<…>>`.
        let class_name = obj.get_real_class_name(&globals.store);
        if class_name.starts_with("#<") {
            return Err(MonorubyErr::typeerr(format!(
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
            return Err(MonorubyErr::typeerr(format!(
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
                    crate::builtins::time::time_utc_offset(t),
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
                marshal_dump_value(
                    buf,
                    Value::integer(offset as i64),
                    vm,
                    globals,
                    symbols,
                    objects, limit,
                )?;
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
fn marshal_dump_value(
    buf: &mut Vec<u8>,
    obj: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    symbols: &mut Vec<IdentId>,
    objects: &mut DumpLinks,
    limit: i32,
) -> Result<()> {
    // `Marshal.dump(obj, limit)`: CRuby checks the remaining depth for
    // *every* object, immediates included, before writing anything, and
    // spends one level per nesting step. A negative limit (the default)
    // never reaches 0, so it never runs out.
    if limit == 0 {
        return Err(MonorubyErr::argumenterr("exceed depth limit"));
    }
    let limit = limit - 1;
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
                    return Ok(());
                }
            }
            if marshal_emit_link(buf, obj, vm, objects) {
                return Ok(());
            }
            marshal_write_bignum(buf, n);
        }
        RV::Float(f) => {
            if marshal_emit_link(buf, obj, vm, objects) {
                return Ok(());
            }
            marshal_write_float(buf, f);
        }
        RV::Symbol(id) => {
            marshal_write_symbol(buf, id, symbols);
        }
        RV::String(s) => {
            if marshal_emit_link(buf, obj, vm, objects) {
                return Ok(());
            }
            let bytes = s.as_bytes().to_vec();
            let enc = s.encoding();
            // The link table holds the String from here on; what is held
            // for its ivars is let go once they are written.
            vm.with_temp_scope(|vm| -> Result<()> {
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
            })?;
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
                return Err(MonorubyErr::typeerr(format!(
                    "no _dump_data is defined for class {}",
                    globals.get_class_name(obj.class())
                )));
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
            let r = vm.with_temp_scope(|vm| -> Result<()> {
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
                // Check for Array and Hash via ty()
                match obj.ty() {
                    Some(ObjTy::ARRAY) => {
                        // Snapshot the elements so re-entrant user code
                        // invoked while dumping can't invalidate the
                        // borrow into the live array. That code may
                        // remove the rest from it, so they are held.
                        let elems =
                            Snapshot::hold(vm, obj.as_array_inner().iter().copied().collect());
                        let ivars = marshal_ivars(vm, globals, obj);
                        let has_ivars = !ivars.is_empty();
                        if has_ivars {
                            buf.push(b'I');
                        }
                        marshal_write_extended_and_class(
                            buf, globals, obj, ARRAY_CLASS, symbols,
                        )?;
                        buf.push(b'[');
                        marshal_write_fixnum(buf, elems.len() as i32);
                        for i in 0..elems.len() {
                            let elem = elems.get(i);
                            marshal_dump_value(buf, elem, vm, globals, symbols, objects, limit)?;
                        }
                        if has_ivars {
                            marshal_write_ivar_block(
                                buf, &ivars, vm, globals, symbols, objects, limit,
                            )?;
                        }
                    }
                    Some(ObjTy::CLASS) | Some(ObjTy::MODULE) => {
                        // Class ⇒ 'c', Module ⇒ 'm', payload is the
                        // qualified name as a length-prefixed string.
                        // CRuby raises TypeError on anonymous classes;
                        // monoruby renders them as `#<Class:0x...>`,
                        // which is not a constant path.
                        let is_module = obj.ty() == Some(ObjTy::MODULE);
                        let class_id = obj.as_class_id();
                        let class_name = globals.get_class_name(class_id);
                        if class_name.starts_with("#<") {
                            return Err(MonorubyErr::typeerr(format!(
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
                    }
                    Some(ObjTy::RANGE) => {
                        // Serialize Range as a generic 'o' object with the
                        // three ivars CRuby uses, in CRuby's order:
                        // :excl, :begin, :end. An anonymous Range subclass
                        // cannot be dumped.
                        let range_class = obj.get_real_class_name(&globals.store);
                        if range_class.starts_with("#<") {
                            return Err(MonorubyErr::typeerr(format!(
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
                    }
                    Some(ObjTy::HASH) if obj.is_kind_of(&globals.store, SET_CLASS) => {
                        marshal_dump_set(buf, obj, vm, globals, symbols, objects, limit)?;
                    }
                    Some(ObjTy::HASH) => {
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
                            return Err(MonorubyErr::typeerr(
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
                        for i in 0..pairs.len() / 2 {
                            let k = pairs.get(2 * i);
                            marshal_dump_value(buf, k, vm, globals, symbols, objects, limit)?;
                            let v = pairs.get(2 * i + 1);
                            marshal_dump_value(buf, v, vm, globals, symbols, objects, limit)?;
                        }
                        if let Some(d) = default {
                            marshal_dump_value(buf, d, vm, globals, symbols, objects, limit)?;
                        }
                        if has_ivars {
                            marshal_write_ivar_block(
                                buf, &ivars, vm, globals, symbols, objects, limit,
                            )?;
                        }
                    }
                    Some(ObjTy::OBJECT) => {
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
                            return Err(MonorubyErr::typeerr(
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
                            return Err(MonorubyErr::typeerr(format!(
                                "no _dump_data is defined for class {class_name}"
                            )));
                        }
                        if class_name.starts_with("#<") {
                            return Err(MonorubyErr::typeerr(format!(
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
                                return Err(MonorubyErr::typeerr(format!(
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
                        for (name, val) in ivars {
                            marshal_write_symbol(buf, name, symbols);
                            marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
                        }
                    }
                    Some(ObjTy::STRUCT) => {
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
                            return Err(MonorubyErr::typeerr(format!(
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
                                return Err(MonorubyErr::typeerr(format!(
                                    "can't dump anonymous class {}",
                                    name
                                )));
                            }
                            buf.push(b'e');
                            marshal_write_symbol(buf, IdentId::get_id(&name), symbols);
                        }
                        let inner = obj.as_struct();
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
                        for (i, sym) in names.into_iter().enumerate() {
                            marshal_write_symbol(buf, sym, symbols);
                            let val = inner.try_get(i).unwrap_or(Value::nil());
                            marshal_dump_value(buf, val, vm, globals, symbols, objects, limit)?;
                        }
                        if has_ivars {
                            marshal_write_ivar_block(
                                buf, &ivars, vm, globals, symbols, objects, limit,
                            )?;
                        }
                    }
                    Some(ObjTy::REGEXP) => {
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
                    }
                    Some(ObjTy::EXCEPTION) => {
                        // Exception: generic 'o' object whose first two
                        // ivars are the special `:mesg` (message, or nil
                        // when it was never given) and `:bt` (backtrace,
                        // nil unless set), followed by any user ivars.
                        let class_name = obj.get_real_class_name(&globals.store);
                        if class_name.starts_with("#<") {
                            return Err(MonorubyErr::typeerr(format!(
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
                        for (name, id) in globals.store[obj.class()].ivar_names() {
                            let Some(val) = rval.get_ivar_by_ivarid(*id) else {
                                continue;
                            };
                            let wire = if !name.is_hidden_ivar() {
                                *name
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
                            } else if at_raise.is_some_and(|bits| bits & ivar_slot_bit(*id) == 0) {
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
                    }
                    // T_FILE and T_MATCH are not T_DATA: no `_dump_data`
                    // could help them.
                    Some(ObjTy::IO | ObjTy::MATCHDATA) => {
                        return Err(MonorubyErr::typeerr(format!(
                            "can't dump {}",
                            obj.get_real_class_name(&globals.store)
                        )));
                    }
                    _ => {
                        return Err(MonorubyErr::typeerr(format!(
                            "no _dump_data is defined for class {}",
                            obj.get_real_class_name(&globals.store)
                        )));
                    }
                }
                Ok(())
            });
            r?;
        }
        _ => {
            return Err(MonorubyErr::typeerr(format!(
                "no _dump_data is defined for class {}",
                globals.get_class_name(obj.class())
            )));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// `Marshal.load` 'C' (TYPE_USERCLASS) and 'e' (TYPE_EXTENDED)
    /// tag readers. The dump side is unchanged — only the load
    /// dispatch is exercised here.
    ///
    /// CRuby generates 'C'-tagged bytes for any built-in (`String`,
    /// `Array`, `Hash`, …) instance whose actual class is a user
    /// subclass, and 'e'-tagged bytes when the instance has been
    /// `obj.extend(Module)`'d. monoruby's reader now reconstructs
    /// `Marshal.load` 'u' (TYPE_USERDEF) reader: read the length-
    /// prefixed payload (a raw byte string, *not* a nested marshal
    /// value), then call the class's `_load` class method with it.
    /// The earlier stub mis-decoded the payload as a nested value,
    /// so the length byte was reinterpreted as a tag and the next
    /// dispatch raised
    /// `unsupported marshal type tag: 0xNN ('?')`.
    #[test]
    fn marshal_load_user_def() {
        run_test(
            r##"
            class UD
              def _dump(level); "payload-data"; end
              def self._load(s); n = new; n.instance_variable_set(:@x, s); n; end
            end
            # CRuby-produced bytes for `UD.new`'s _dump value.
            bytes = "\x04\x08\x49\x75\x3a\x07\x55\x44\x11\x70\x61\x79\x6c\x6f\x61\x64\x2d\x64\x61\x74\x61\x06\x3a\x06\x45\x46"
            o = Marshal.load(bytes)
            [o.class, o.instance_variable_get(:@x)]
            "##,
        );
    }

    /// the inner natively, then swaps class / drives `extend` so the
    /// `Marshal.load` 'U' (TYPE_USRMARSHAL) reader: allocate an
    /// instance of the named class and drive its `marshal_load`
    /// with the inner value. CRuby preserves the call shape
    /// (the return value of `marshal_load` is ignored — the
    /// instance itself is the result).
    #[test]
    fn marshal_load_usr_marshal() {
        run_test(
            r##"
            class UMS
              def marshal_dump; "hello-data"; end
              def marshal_load(d); @loaded = d; end
            end
            # CRuby-produced bytes for `UMS.new`'s marshal_dump
            # ("hello-data" packed as an IVar-wrapped String).
            bytes = "\x04\x08\x55\x3a\x08\x55\x4d\x53\x49\x22\x0f\x68\x65\x6c\x6c\x6f\x2d\x64\x61\x74\x61\x06\x3a\x06\x45\x46"
            o = Marshal.load(bytes)
            [o.class, o.instance_variable_get(:@loaded)]
            "##,
        );
    }

    /// loaded object is an instance of the user class / extended
    /// with the named module.
    #[test]
    fn marshal_load_regexp() {
        // CRuby-produced bytes for `/abc/i`: header / 'I' wrap / '/' tag /
        // length(3) / "abc" / 0x01 (=/i) / 1 ivar (E => false). The
        // assertion checks the user-visible state (class / source /
        // options), not Regexp#== — internal-flag round-tripping is
        // out of scope for this load-side test.
        run_test(
            r##"
            bytes = "\x04\x08\x49\x2f\x08\x61\x62\x63\x01\x06\x3a\x06\x45\x46"
            r = Marshal.load(bytes)
            [r.class, r.source, r.options]
            "##,
        );
        // Multi-flag: `/foo/imx` ⇒ flags byte 0x07.
        run_test(
            r##"
            bytes = "\x04\x08\x49\x2f\x08\x66\x6f\x6f\x07\x06\x3a\x06\x45\x46"
            r = Marshal.load(bytes)
            [r.source, r.options]
            "##,
        );
    }

    #[test]
    fn marshal_load_userclass_and_extended() {
        run_test(
            r##"
            class MarshalUC < String; end
            # CRuby-produced bytes for `MarshalUC.new("hi")` (the I'/C
            # wrapper carries the encoding ivar; we only care that the
            # loaded value is an MS instance with the right content).
            bytes = "\x04\x08\x49\x43\x3a\x0e\x4d\x61\x72\x73\x68\x61\x6c\x55\x43\x22\x07\x68\x69\x06\x3a\x06\x45\x46"
            l = Marshal.load(bytes)
            [l, l.class]
            "##,
        );
        run_test(
            r##"
            module MarshalExt; end
            # CRuby-produced bytes for `"x".extend(MarshalExt)`.
            bytes = "\x04\x08\x49\x65\x3a\x0f\x4d\x61\x72\x73\x68\x61\x6c\x45\x78\x74\x22\x06\x78\x06\x3a\x06\x45\x46"
            l = Marshal.load(bytes)
            [l, l.singleton_class.ancestors.include?(MarshalExt)]
            "##,
        );
    }

    /// Error arms of `read_user_class` / `read_extended` —
    /// the constant lookup miss and the "constant exists but is not
    /// a class/module" branches that 88.88% patch coverage flagged.
    #[test]
    fn marshal_load_userclass_and_extended_errors() {
        // 'C' tag naming a constant that does not exist on Object.
        run_test_error(
            r##"
            bytes = "\x04\x08\x49\x43\x3a\x16\x4d\x61\x72\x73\x68\x61\x6c\x55\x43\x5f\x4d\x69\x73\x73\x69\x6e\x67\x22\x07\x68\x69\x06\x3a\x06\x45\x46"
            Marshal.load(bytes)
            "##,
        );
        // 'e' tag naming a missing module.
        run_test_error(
            r##"
            bytes = "\x04\x08\x49\x65\x3a\x0d\x4d\x5f\x65\x5f\x6d\x69\x73\x73\x22\x06\x78\x06\x3a\x06\x45\x46"
            Marshal.load(bytes)
            "##,
        );
        // 'C' tag pointing at a constant that exists but isn't a class.
        run_test_error(
            r##"
            MARSHAL_NOT_A_CLASS = 42
            bytes = "\x04\x08\x49\x43\x3a\x18\x4d\x41\x52\x53\x48\x41\x4c\x5f\x4e\x4f\x54\x5f\x41\x5f\x43\x4c\x41\x53\x53\x22\x07\x68\x69\x06\x3a\x06\x45\x46"
            Marshal.load(bytes)
            "##,
        );
    }

    /// 'S' (TYPE_STRUCT) round-trip and the CRuby-shaped errors:
    /// member-count mismatch and member-name mismatch both raise
    /// `TypeError`. Also exercises the qualified-path lookup
    /// (`Struct::Useful`) via `Struct.new("Name", ...)`.
    #[test]
    fn marshal_struct() {
        // Round-trip a named struct via `Struct.new("Name", ...)`.
        // The qualified path `Struct::Useful` round-trips through
        // the symbol payload and is resolved by the path walker.
        run_test_with_prelude(
            r##"
            s = Struct::MStructA.new(1, "two")
            t = Marshal.load(Marshal.dump(s))
            [t.class.name, t.a, t.b]
            "##,
            r##"
            Struct.new("MStructA", :a, :b)
            "##,
        );
        // Round-trip a top-level struct constant. monoruby's
        // `get_class_name` returns the bare name, which the path
        // walker resolves directly off Object.
        run_test_with_prelude(
            r##"
            s = MStructB.new(:sym, [1, 2, 3])
            t = Marshal.load(Marshal.dump(s))
            [t.class.name, t.x, t.y]
            "##,
            r##"
            MStructB = Struct.new(:x, :y)
            "##,
        );
        // Wrong member count ⇒ TypeError.
        run_test_error(
            r##"
            MStructC = Struct.new(:a, :b)
            bytes = Marshal.dump(MStructC.new(1, 2))
            Object.send(:remove_const, :MStructC)
            MStructC = Struct.new(:a, :b, :c)
            Marshal.load(bytes)
            "##,
        );
        // Member name mismatch ⇒ TypeError.
        run_test_error(
            r##"
            MStructD = Struct.new(:a, :b)
            bytes = Marshal.dump(MStructD.new(1, 2))
            Object.send(:remove_const, :MStructD)
            MStructD = Struct.new(:a, :z)
            Marshal.load(bytes)
            "##,
        );
        // Class name in marshal data refers to a constant that
        // exists but is not a Struct ⇒ TypeError.
        run_test_error(
            r##"
            MStructE = Struct.new(:a)
            bytes = Marshal.dump(MStructE.new(1))
            Object.send(:remove_const, :MStructE)
            MStructE = 42
            Marshal.load(bytes)
            "##,
        );
        // Anonymous Struct dump ⇒ TypeError (no constant path to
        // serialize). Covers the `class_name.starts_with("#<")` arm
        // on the dump side.
        run_test_error(
            r##"
            anon = Struct.new(:a)
            Marshal.dump(anon.new(1))
            "##,
        );
        // Class name in marshal data does not resolve to any
        // constant ⇒ ArgumentError. Hand-crafted 'S' payload naming
        // an undefined `MStructMissing`.
        run_test_error(
            r##"
            bytes = "\x04\x08S:\x14MStructMissing\x06:\x06ai\x06"
            Marshal.load(bytes)
            "##,
        );
        // Class resolves to a regular (non-Struct) class without
        // `/members` ⇒ TypeError "is not a Struct". Covers the
        // `lookup_struct_members` miss arm. Hand-crafted bytes
        // (symbol length 17 ⇒ marshal_int 0x16).
        run_test_error(
            r##"
            class MStructNotAStruct; end
            bytes = "\x04\x08S:\x16MStructNotAStruct\x06:\x06ai\x06"
            Marshal.load(bytes)
            "##,
        );
        // Round-trip a *direct* subclass of a `Struct.new`-produced
        // class (`/members` lives on the anonymous superclass).
        // Regression guard: a non-walking lookup raised `TypeError:
        // ... is not a Struct` on load and panicked on dump.
        // The superclass is hoisted to a constant so the JIT
        // warm-up reruns don't trip `superclass mismatch`.
        run_test(
            r##"
            MStructBase ||= Struct.new(:p, :q)
            class MStructInherited < MStructBase; end unless defined?(MStructInherited)
            s = MStructInherited.new("a", "b")
            t = Marshal.load(Marshal.dump(s))
            [t.class.name, t.p, t.q]
            "##,
        );
    }

    /// 'd' (TYPE_DATA): allocate the named class and drive
    /// `instance._load_data(value)`. The class must define
    /// `_load_data` (else `TypeError`). CRuby only emits this tag
    /// for `T_DATA` objects, so the load path is exercised with
    /// hand-crafted bytes (monoruby-only assertions).
    #[test]
    fn marshal_load_data() {
        // 'd' + symbol("MDataOk") (len 7 ⇒ 0x0c) + Fixnum 1.
        let v = run_test_no_result_check(
            r##"
            class MDataOk
              def _load_data(v); @v = v; end
            end
            obj = Marshal.load("\x04\x08d:\x0cMDataO" + "k" + "i\x06")
            raise "bad class" unless obj.class.name == "MDataOk"
            raise "bad value" unless obj.instance_variable_get(:@v) == 1
            obj.instance_variable_get(:@v)
            "##,
        );
        // _load_data received Fixnum 1.
        assert_eq!(v.try_fixnum(), Some(1));
        // Missing `_load_data` ⇒ TypeError.
        run_test_error(
            r##"
            class MDataNo; end
            Marshal.load("\x04\x08d:\x0cMDataN" + "o" + "i\x06")
            "##,
        );
        // Class name not resolvable ⇒ ArgumentError "undefined
        // class/module" (the resolve_class_path miss arm).
        run_test_error(
            r##"
            Marshal.load("\x04\x08d:\x12MDataNeverDef" + "i\x06")
            "##,
        );
    }

    /// The instance a 'd' (TYPE_DATA) record makes takes no slot of the
    /// link table, so it is held until the load is over: here it is a
    /// Hash key, waiting while its value is read, whose `marshal_load`
    /// collects. Freed, it was the dead key the pair was stored under.
    /// Monoruby-only, as `marshal_load_data` is: CRuby takes a 'd'
    /// record only for a T_DATA class.
    #[test]
    fn marshal_load_data_instance_survives_collection() {
        // '{' + 1 pair: 'd' + symbol("MDataGc") (len 7 ⇒ 0x0c) + the
        // payload "p1", then the value.
        let v = run_test_no_result_check(
            r##"
            class MDataGc
              def _load_data(v) = @v = v
              attr_reader :v
            end
            class MDataGcOnLoad
              def marshal_dump = 0
              def marshal_load(_) = (GC.start; $md_junk = Array.new(20000) { MDataGc.allocate }; nil)
            end
            blob = "\x04\x08{\x06d:\x0cMDataGc".b + Marshal.dump("p1".b)[2..] + Marshal.dump(MDataGcOnLoad.new)[2..]
            r = 3.times.map { Marshal.load(blob).keys.map { [_1.class.name, _1.v] } }.uniq
            raise r.inspect unless r == [[["MDataGc", "p1"]]]
            1
            "##,
        );
        assert_eq!(v.try_fixnum(), Some(1));
    }

    /// 'c' (TYPE_CLASS), 'm' (TYPE_MODULE) and 'M' (TYPE_MODULE_OLD)
    /// references: round-trip yields the same object (`.equal?`) and
    /// the tag/type mismatch arms both raise `TypeError`.
    #[test]
    fn marshal_class_and_module() {
        // Round-trip a class via 'c'.
        run_test(
            r##"
            bytes = Marshal.dump(String)
            t = Marshal.load(bytes)
            [t.equal?(String), bytes.bytes[2].chr]
            "##,
        );
        // Round-trip a module via 'm'.
        run_test(
            r##"
            bytes = Marshal.dump(Enumerable)
            t = Marshal.load(bytes)
            [t.equal?(Enumerable), bytes.bytes[2].chr]
            "##,
        );
        // 'M' (TYPE_MODULE_OLD) accepts both classes and modules.
        // Hand-crafted bytes since CRuby no longer emits this tag.
        run_test(
            r##"
            # 'M' + length(6 ⇒ marshal_int 0x0b) + "String"
            class_bytes  = "\x04\x08M\x0bString"
            # 'M' + length(10 ⇒ marshal_int 0x0f) + "Enumerable"
            module_bytes = "\x04\x08M\x0fEnumerable"
            [Marshal.load(class_bytes).equal?(String),
             Marshal.load(module_bytes).equal?(Enumerable)]
            "##,
        );
        // 'c' naming a Module ⇒ TypeError.
        run_test_error(
            r##"
            Marshal.load(Marshal.dump(Enumerable).sub("m", "c"))
            "##,
        );
        // 'm' naming a Class ⇒ TypeError.
        run_test_error(
            r##"
            Marshal.load(Marshal.dump(String).sub("c", "m"))
            "##,
        );
        // 'c' naming a constant that does not exist ⇒ ArgumentError.
        run_test_error(
            r##"
            # 'c' + length(13 ⇒ marshal_int 0x12) + "MMissingClass"
            Marshal.load("\x04\x08c\x12MMissingClass")
            "##,
        );
        // 'm' naming a missing constant ⇒ ArgumentError. Same shape
        // as the 'c' case, just under the module reader.
        run_test_error(
            r##"
            # 'm' + length(13 ⇒ marshal_int 0x12) + "MMissingModul"
            Marshal.load("\x04\x08m\x12MMissingModul")
            "##,
        );
        // 'M' (TYPE_MODULE_OLD) naming a missing constant ⇒ ArgumentError.
        run_test_error(
            r##"
            # 'M' + length(13 ⇒ marshal_int 0x12) + "MMissingThing"
            Marshal.load("\x04\x08M\x12MMissingThing")
            "##,
        );
        // Dump of an anonymous class ⇒ TypeError.
        run_test_error(
            r##"
            Marshal.dump(Class.new)
            "##,
        );
        // Dump of an anonymous module ⇒ TypeError.
        run_test_error(
            r##"
            Marshal.dump(Module.new)
            "##,
        );
    }

    /// CRuby's `Marshal.dump(obj, port=nil, level=-1)` accepts 1..3
    /// args, with an Integer second arg being interpreted as the
    /// recursion-depth limit (not a port). `Marshal.load` accepts
    /// `(source, proc=nil)`. Cover both arity arms and the IO-port
    /// write-back form.
    #[test]
    fn marshal_dump_load_arity() {
        run_test_with_prelude(
            r##"
            res = []
            # (obj, level) — Integer 2nd arg is the depth limit, NOT a port.
            res << (Marshal.dump(123, -1) == Marshal.dump(123))
            # (obj, port) — bytes flow to the writer; the call returns the writer.
            io = StringIO.new
            ret = Marshal.dump([1, 2, 3], io)
            res << ret.equal?(io)
            res << (Marshal.load(io.string) == [1, 2, 3])
            # (obj, port, level) — the level is accepted (and ignored).
            io2 = StringIO.new
            Marshal.dump("hi", io2, -1)
            res << (Marshal.load(io2.string) == "hi")
            # Non-writer port ⇒ TypeError, matching CRuby's text.
            begin
              Marshal.dump(1, Object.new)
            rescue TypeError => e
              res << e.message
            end
            # Marshal.load accepts a proc as the second arg (ignored).
            res << Marshal.load(Marshal.dump(:sym), proc { |_| })
            res
            "##,
            r##"require "stringio""##,
        );
    }

    #[test]
    fn marshal_dump_load() {
        //run_test("Marshal.dump(-0.0)"); // monoruby doesn't preserve -0.0 literal yet
        run_tests(&[
            "Marshal.dump(nil)",
            "Marshal.dump(true)",
            "Marshal.dump(false)",
            "Marshal.dump(0)",
            "Marshal.dump(1)",
            "Marshal.dump(-1)",
            "Marshal.dump(5)",
            "Marshal.dump(-5)",
            "Marshal.dump(122)",
            "Marshal.dump(-123)",
            "Marshal.dump(123)",
            "Marshal.dump(-124)",
            "Marshal.dump(255)",
            "Marshal.dump(256)",
            "Marshal.dump(65535)",
            "Marshal.dump(65536)",
            "Marshal.dump(0xffffff)",
            "Marshal.dump(0x1000000)",
            "Marshal.dump(0x3fffffff)",
            "Marshal.dump(-0x40000000)",
            "Marshal.dump(0x40000000)",
            "Marshal.dump(-0x40000001)",
            "Marshal.dump(2**64)",
            "Marshal.dump(-(2**64))",
            "Marshal.dump(0.0)",
            "Marshal.dump(1.0)",
            "Marshal.dump(-1.5)",
            "Marshal.dump(1.0/0)",
            "Marshal.dump(-1.0/0)",
            "Marshal.dump(0.0/0.0)",
            "Marshal.dump(3.14159265358979)",
            "Marshal.dump(100.0)",
            "Marshal.dump(12.0)",
            "Marshal.dump(0.1)",
            "Marshal.dump(0.001)",
            "Marshal.dump(1.23e5)",
            "Marshal.dump(1.23e-5)",
            "Marshal.dump(1.7976931348623157e308)",
            "Marshal.dump(0.0001)",
            "Marshal.dump(0.00001)",
            "Marshal.dump(-100.0)",
            "Marshal.dump(-1.23e-5)",
            "Marshal.dump(2.718281828459045)",
            "Marshal.dump(10.0)",
            "Marshal.dump(1000.0)",
            "Marshal.dump(:hello)",
            "Marshal.dump(:foo)",
            "Marshal.dump(:\"\")",
            "Marshal.dump(:a)",
            "Marshal.dump(:marshal_test_symbol)",
            r#"Marshal.dump("hello")"#,
            r#"Marshal.dump("")"#,
            r#"Marshal.dump("a")"#,
            r#"Marshal.dump("hello world")"#,
            r#"Marshal.dump("hello".b)"#,
            r#"Marshal.dump("".b)"#,
            "Marshal.dump([])",
            "Marshal.dump([1, 2, 3])",
            r#"Marshal.dump([1, "hello", :foo, nil, true, false])"#,
            "Marshal.dump([[1, 2], [3, 4]])",
            "Marshal.dump({})",
            r#"Marshal.dump({a: 1, b: 2})"#,
            r#"Marshal.dump({"key" => "value"})"#,
            "Marshal.load(Marshal.dump(nil))",
            "Marshal.load(Marshal.dump(true))",
            "Marshal.load(Marshal.dump(false))",
            "Marshal.load(Marshal.dump(0))",
            "Marshal.load(Marshal.dump(1))",
            "Marshal.load(Marshal.dump(-1))",
            "Marshal.load(Marshal.dump(122))",
            "Marshal.load(Marshal.dump(-123))",
            "Marshal.load(Marshal.dump(123))",
            "Marshal.load(Marshal.dump(-124))",
            "Marshal.load(Marshal.dump(255))",
            "Marshal.load(Marshal.dump(256))",
            "Marshal.load(Marshal.dump(65535))",
            "Marshal.load(Marshal.dump(65536))",
            "Marshal.load(Marshal.dump(0xffffff))",
            "Marshal.load(Marshal.dump(0x1000000))",
            "Marshal.load(Marshal.dump(0x3fffffff))",
            "Marshal.load(Marshal.dump(-0x40000000))",
            "Marshal.load(Marshal.dump(0x40000000))",
            "Marshal.load(Marshal.dump(-0x40000001))",
            "Marshal.load(Marshal.dump(2**64))",
            "Marshal.load(Marshal.dump(-(2**64)))",
            "Marshal.load(Marshal.dump(0.0))",
            "Marshal.load(Marshal.dump(1.0))",
            "Marshal.load(Marshal.dump(-1.5))",
            "Marshal.load(Marshal.dump(3.14159265358979))",
            "Marshal.load(Marshal.dump(100.0))",
            "Marshal.load(Marshal.dump(0.1))",
            "Marshal.load(Marshal.dump(:hello))",
            "Marshal.load(Marshal.dump(:foo))",
            "Marshal.load(Marshal.dump(:a))",
            r#"Marshal.load(Marshal.dump("hello"))"#,
            r#"Marshal.load(Marshal.dump(""))"#,
            r#"Marshal.load(Marshal.dump("hello world"))"#,
            r#"Marshal.load(Marshal.dump("hello".b))"#,
            "Marshal.load(Marshal.dump([]))",
            "Marshal.load(Marshal.dump([1, 2, 3]))",
            r#"Marshal.load(Marshal.dump([1, "hello", :foo, nil, true, false]))"#,
            "Marshal.load(Marshal.dump([[1, 2], [3, 4]]))",
            "Marshal.load(Marshal.dump({}))",
            r#"Marshal.load(Marshal.dump({a: 1, b: 2}))"#,
            r#"Marshal.load(Marshal.dump({"key" => "value"}))"#,
            r#"Marshal.load(Marshal.dump({a: [1, 2, 3], b: "hello", c: {d: :e}}))"#,
        ]);
    }

    #[test]
    fn marshal_dump_user_object() {
        run_test(
            r#"
            class Foo
              def initialize(x, y)
                @x = x
                @y = y
              end
            end
            Marshal.dump(Foo.new(1, 2))
        "#,
        );
        run_test(
            r#"
            class Bar
              def initialize
                @name = "hello"
                @value = 42
                @items = [1, 2, 3]
              end
            end
            Marshal.dump(Bar.new)
        "#,
        );
    }

    #[test]
    fn marshal_roundtrip_user_object() {
        run_test(
            r#"
            class Foo
              attr_accessor :x, :y
              def initialize(x, y)
                @x = x
                @y = y
              end
            end
            obj = Marshal.load(Marshal.dump(Foo.new(1, 2)))
            [obj.class.name, obj.x, obj.y]
        "#,
        );
        run_test(
            r#"
            class Baz
              attr_accessor :name, :items
              def initialize
                @name = "test"
                @items = [1, :foo, nil]
              end
            end
            obj = Marshal.load(Marshal.dump(Baz.new))
            [obj.name, obj.items]
        "#,
        );
    }

    #[test]
    fn marshal_load_errors() {
        // Empty data
        run_test_error(r#"Marshal.load("")"#);
        // Too short (only 1 byte)
        run_test_error(r#"Marshal.load("\x04")"#);
        // Wrong version
        run_test_error(r#"Marshal.load("\x03\x08")"#);
        // Unsupported type tag
        run_test_error(r#"Marshal.load("\x04\x08Q")"#);
    }

    #[test]
    fn marshal_dump_regexp() {
        run_tests(&[
            // Regexp now round-trips through the '/' dump tag.
            r#"Marshal.dump(/foo/im).bytes"#,
            r#"
            r = Marshal.load(Marshal.dump(/foo/im))
            [r.source, r.options]
            "#,
            r#"Marshal.load(Marshal.dump(/foo/n)).source"#,
        ]);
    }

    #[test]
    fn marshal_dump_cyclic_array() {
        // CRuby resolves self-references through the object link table,
        // so a recursive array round-trips instead of raising.
        run_test(
            r#"
            a = []
            a << a
            b = Marshal.load(Marshal.dump(a))
            b.equal?(b[0])
            "#,
        );
    }

    #[test]
    fn marshal_dump_cyclic_hash() {
        run_test(
            r#"
            h = {}
            h[:self] = h
            g = Marshal.load(Marshal.dump(h))
            g.equal?(g[:self])
            "#,
        );
    }

    #[test]
    fn marshal_dump_marshal_dump_protocol() {
        // #marshal_dump / #marshal_load round-trip through the 'U' tag.
        run_test(
            r#"
            class MDProto
              attr_reader :x
              def initialize(x); @x = x; end
              def marshal_dump; [@x, "extra"]; end
              def marshal_load(a); @x = a[0]; end
            end
            Marshal.load(Marshal.dump(MDProto.new(42))).x
            "#,
        );
        // #marshal_dump takes precedence and shares a link slot on reuse.
        run_test(
            r#"
            class MDProto2
              def initialize(x); @x = x; end
              def marshal_dump; @x; end
              def marshal_load(a); @x = a; end
            end
            m = MDProto2.new(1)
            Marshal.dump([m, m]).bytes
            "#,
        );
    }

    #[test]
    fn marshal_dump_dump_protocol() {
        // #_dump / ._load round-trip through the 'u' tag.
        run_test(
            r#"
            class UDProto
              attr_reader :s
              def initialize(s); @s = s; end
              def _dump(level); @s.to_s; end
              def self._load(str); UDProto.new(str.to_i); end
            end
            Marshal.load(Marshal.dump(UDProto.new(7))).s
            "#,
        );
        run_test(
            r#"
            class UDProto2
              def initialize(s); @s = s; end
              def _dump(level); @s; end
              def self._load(str); UDProto2.new(str); end
            end
            u = UDProto2.new("hi")
            Marshal.dump([u, u]).bytes
            "#,
        );
        // A #_dump that returns a non-String raises TypeError.
        run_test_error(
            r#"
            class BadDump
              def _dump(level); 123; end
            end
            Marshal.dump(BadDump.new)
            "#,
        );
    }

    #[test]
    fn marshal_load_freeze() {
        run_tests(&[
            // `freeze: true` deep-freezes reconstructed objects but leaves
            // classes/modules mutable.
            r#"Marshal.load(Marshal.dump("foo"), freeze: true).frozen?"#,
            r#"Marshal.load(Marshal.dump([1, 2, 3]), freeze: true).frozen?"#,
            r#"Marshal.load(Marshal.dump({foo: 42}), freeze: true).frozen?"#,
            r#"
            o = Object.new
            a = Marshal.load(Marshal.dump([o]), freeze: true)
            [a.frozen?, a[0].frozen?]
            "#,
            r#"Marshal.load(Marshal.dump(String), freeze: true).frozen?"#,
            r#"Marshal.load(Marshal.dump("bar")).frozen?"#,
        ]);
    }

    #[test]
    fn marshal_load_float_mantissa_extension() {
        run_tests(&[
            // CRuby appends a legacy '\0' + mantissa blob after the decimal
            // text; the load path must parse the textual prefix and ignore
            // the trailing raw bytes.
            r#"Marshal.load("\x04\bf\v1.3\x00\xcc\xcd")"#,
            r#"Marshal.load(Marshal.dump(1.3)) == 1.3"#,
        ]);
    }

    #[test]
    fn marshal_time_roundtrip() {
        // Time is serialized via its private #_dump / ._load hooks; the
        // core wall-clock fields must survive a round-trip.
        run_test(
            r#"
            t = Time.utc(2020, 1, 2, 3, 4, 5)
            r = Marshal.load(Marshal.dump(t))
            [r.year, r.month, r.day, r.hour, r.min, r.sec, r.utc?]
            "#,
        );
    }

    /// The sub-microsecond part of a `Time` dump older than the
    /// `:nano_num` / `:nano_den` pair.
    ///
    /// Ruby 1.9.1 and older wrote only `:submicro`, up to three decimal
    /// digits packed two to a byte, and CRuby still reads it when the
    /// pair is absent. The dumps here are real ones with that pair cut
    /// out, so the field is the only record of anything finer than a
    /// microsecond.
    #[test]
    fn marshal_time_submicro_only() {
        run_test(
            r#"
            def as_191(t)
              d = Marshal.dump(t)
              i = d.index(":\rnano_num")
              j = d.index(":\rsubmicro")
              return nil unless i && j
              # the ivar count sits just before the first ivar
              head = d[0, i]
              head = head[0..-2] + (head[-1].ord - 2).chr
              head + d[j..-1]
            end
            [1, 12, 123, 333333333, 999999999, 123456789, 500000001].map do |ns|
              t = Time.at(0, ns, :nanosecond).utc
              d = as_191(t)
              d.nil? ? nil : Marshal.load(d).nsec
            end
            "#,
        );
        // A `:nano_num` that is not an Integer at all is no record
        // either, so the same fallback answers.
        run_test(
            r#"
            t = Time.at(0) + Rational(1, 3)
            d = Marshal.dump(t)
            i = d.index("nano_num")
            [Marshal.load(d[0, i + 8] + "0" + d[(i + 12)..-1]).nsec, t.nsec]
            "#,
        );
    }

    #[test]
    fn marshal_nested_class_roundtrip() {
        // A '`o`'/'`u`'/'`U`'-tagged object whose class lives under a
        // namespace must resolve via the full `::` path on load.
        run_test(
            r#"
            module MShip
              class Widget
                attr_reader :n
                def initialize(n); @n = n; end
              end
            end
            Marshal.load(Marshal.dump(MShip::Widget.new(3))).n
            "#,
        );
        run_test(
            r#"
            module MShip2
              class Blob
                def _dump(l); "z"; end
                def self._load(s); Blob.new; end
              end
            end
            Marshal.load(Marshal.dump(MShip2::Blob.new)).class.to_s
            "#,
        );
    }

    #[test]
    fn marshal_builtin_ivars() {
        run_tests(&[
            // Array / Hash / String carrying user instance variables dump
            // with an 'I' wrapper and round-trip.
            r#"
            a = [1, 2]
            a.instance_variable_set(:@foo, 5)
            Marshal.dump(a).bytes
            "#,
            r#"
            a = [1, 2]
            a.instance_variable_set(:@foo, 5)
            r = Marshal.load(Marshal.dump(a))
            [r, r.instance_variable_get(:@foo)]
            "#,
            r#"
            h = {a: 1}
            h.instance_variable_set(:@foo, 5)
            r = Marshal.load(Marshal.dump(h))
            [r, r.instance_variable_get(:@foo)]
            "#,
            r#"
            s = "str"
            s.instance_variable_set(:@foo, 5)
            r = Marshal.load(Marshal.dump(s))
            [r, r.instance_variable_get(:@foo)]
            "#,
        ]);
    }

    #[test]
    fn marshal_builtin_subclass() {
        // A subclass of a built-in dumps with the 'C' tag and reloads as
        // the subclass.
        run_test(
            r#"
            class MyArr < Array; end
            Marshal.dump(MyArr.new([1, 2])).bytes
            "#,
        );
        run_test(
            r#"
            class MyArr2 < Array; end
            r = Marshal.load(Marshal.dump(MyArr2.new([1, 2])))
            [r.class.to_s, r.to_a]
            "#,
        );
        run_test(
            r#"
            class MyStr < String; end
            r = Marshal.load(Marshal.dump(MyStr.new("hi")))
            [r.class.to_s, r.to_s]
            "#,
        );
    }

    #[test]
    fn marshal_extended_object() {
        // An object extended with a module dumps with the 'e' tag and
        // the extension survives a round-trip.
        run_test(
            r#"
            module MExt; end
            a = [9]
            a.extend(MExt)
            Marshal.dump(a).bytes
            "#,
        );
        run_test(
            r#"
            module MExt2; end
            a = [9]
            a.extend(MExt2)
            r = Marshal.load(Marshal.dump(a))
            [r, r.singleton_class.include?(MExt2)]
            "#,
        );
    }

    #[test]
    fn marshal_coverage_extras() {
        // Named (non UTF-8/US-ASCII) string encoding → `:encoding "name"`.
        run_test(r#"Marshal.dump("a".encode("EUC-JP")).bytes"#);
        run_test(r#"Marshal.load(Marshal.dump("a".encode("EUC-JP"))).encoding.to_s"#);
        // Struct extended with a module.
        run_test(
            r#"
            module MSx; end
            SX = Struct.new(:a)
            s = SX.new(1)
            s.extend(MSx)
            r = Marshal.load(Marshal.dump(s))
            [r.a, r.singleton_class.include?(MSx)]
            "#,
        );
        // Object extended with a module, round-tripped.
        run_test(
            r#"
            module MOx; end
            o = Object.new
            o.extend(MOx)
            r = Marshal.load(Marshal.dump(o))
            r.singleton_class.include?(MOx)
            "#,
        );
        // Hash / Regexp subclasses reload as the subclass.
        run_test(
            r#"
            class HSub < Hash; end
            h = HSub.new
            h[:a] = 1
            r = Marshal.load(Marshal.dump(h))
            [r.class.to_s, r[:a]]
            "#,
        );
        run_test(
            r#"
            class RSub < Regexp; end
            r = Marshal.load(Marshal.dump(RSub.new("x")))
            [r.class.to_s, r.source]
            "#,
        );
        // Anonymous Struct subclass cannot be dumped.
        run_test_error(r#"Marshal.dump(Struct.new(:a).new(1))"#);
    }

    #[test]
    fn marshal_load_proc_containers() {
        run_tests(&[
            // The proc visits hash keys/values and struct members, and works
            // together with freeze: true.
            r#"
            ret = []
            Marshal.load(Marshal.dump({a: 1, b: 2}), proc { |o| ret << o.inspect; o })
            ret
            "#,
            r#"
            S = Struct.new(:a, :b)
            ret = []
            Marshal.load(Marshal.dump(S.new(1, 2)), proc { |o| ret << o.inspect; o })
            ret.size
            "#,
            r#"
            ret = []
            r = Marshal.load(Marshal.dump([1, "x"]), proc { |o| ret << o.frozen?; o }, freeze: true)
            [r.frozen?, ret.last]
            "#,
        ]);
    }

    #[test]
    fn marshal_load_proc() {
        run_tests(&[
            // The load proc is called on every reconstructed value, children
            // before their parent.
            r#"
            ret = []
            Marshal.load(Marshal.dump([1, 2]), proc { |o| ret << o.inspect; o })
            ret
            "#,
            r#"
            ret = []
            Marshal.load(Marshal.dump([[1], 2]), proc { |o| ret << o.inspect; o })
            ret
            "#,
            // A self-reference into an object still being built is not visited.
            r#"
            a = [1]
            a << a
            ret = []
            Marshal.load(Marshal.dump(a), proc { |o| ret << o.inspect; o })
            ret.size
            "#,
            // Object links are visited; symbol links are not.
            r#"
            s = "x"
            ret = []
            Marshal.load(Marshal.dump([s, s]), proc { |o| ret << o.inspect; o })
            ret
            "#,
        ]);
    }

    #[test]
    fn marshal_restore_alias() {
        run_tests(&[
            // Marshal.restore is the very same method object as Marshal.load.
            r#"Marshal.method(:restore) == Marshal.method(:load)"#,
            r#"Marshal.restore(Marshal.dump([1, 2, 3]))"#,
        ]);
    }

    #[test]
    fn marshal_range_bytes() {
        run_tests(&[
            // Range dumps as an 'o' object with :excl, :begin, :end (in that
            // order) and round-trips.
            r#"Marshal.dump(1..10).bytes"#,
            r#"Marshal.dump(1...5).bytes"#,
            r#"
            r = Marshal.load(Marshal.dump(1...5))
            [r.begin, r.end, r.exclude_end?]
            "#,
        ]);
    }

    #[test]
    fn marshal_struct_ivars() {
        run_tests(&[
            // A Struct that carries user ivars dumps with an 'I' wrapper.
            r#"
            S = Struct.new(:a, :b)
            s = S.new(1, 2)
            s.instance_variable_set(:@x, 9)
            Marshal.dump(s).bytes
            "#,
            r#"
            S2 = Struct.new(:a, :b)
            s = S2.new(1, 2)
            s.instance_variable_set(:@x, 9)
            r = Marshal.load(Marshal.dump(s))
            [r.a, r.b, r.instance_variable_get(:@x)]
            "#,
        ]);
    }

    #[test]
    fn marshal_symbol_load_encoding() {
        run_tests(&[
            // A plain non-ASCII symbol loads as binary; an 'I'-wrapped one
            // loads under its recorded encoding (and a UTF-8 one is identity-
            // equal to the same literal symbol).
            r#"Marshal.load("\x04\b:\b\xE2\x86\x92".b).encoding.to_s"#,
            r#"
            s = Marshal.load("\x04\bI:\b\xE2\x86\x92\x06:\x06ET".b)
            [s.to_s, s.encoding.to_s, s == "→".to_sym]
            "#,
            // Two UTF-8 symbols sharing the encoding link.
            r#"
            dump = "\x04\b[\aI:\t\xE2\x82\xACa\x06:\x06ETI:\t\xE2\x82\xACb\x06;\x06T".b
            Marshal.load(dump).map { |s| [s.to_s, s.encoding.to_s] }
            "#,
        ]);
    }

    #[test]
    fn marshal_load_malformed() {
        // Reader error paths: unsupported tag, truncated data, wrong
        // version header, bad symbol/object back-references.
        run_test_error(r#"Marshal.load("\x04\bx".b)"#);
        run_test_error(r#"Marshal.load("\x04".b)"#);
        run_test_error(r#"Marshal.load("\x03\bi\x06".b)"#);
        run_test_error(r#"Marshal.load("\x04\b;\x00".b)"#);
        run_test_error(r#"Marshal.load("\x04\b@\x00".b)"#);
    }

    #[test]
    fn marshal_numeric_edges() {
        run_tests(&[
            // Float special values and a large Bignum round-trip.
            r#"Marshal.load(Marshal.dump(Float::INFINITY)) == Float::INFINITY"#,
            r#"Marshal.load(Marshal.dump(-Float::INFINITY)) == -Float::INFINITY"#,
            r#"Marshal.load(Marshal.dump(Float::NAN)).nan?"#,
            r#"Marshal.load(Marshal.dump(0.0)) == 0.0"#,
            r#"Marshal.load(Marshal.dump(-0.0)).to_s"#,
            r#"Marshal.load(Marshal.dump(10 ** 100)) == 10 ** 100"#,
            r#"Marshal.load(Marshal.dump(-(2 ** 80))) == -(2 ** 80)"#,
        ]);
    }

    #[test]
    fn marshal_time_zone_offset() {
        run_tests(&[
            // A UTC time dumps `:zone "UTC"` and reloads as UTC.
            r#"
            t = Time.utc(2012, 1, 1)
            r = Marshal.load(Marshal.dump(t))
            [r.utc?, r.year, r.month, r.day]
            "#,
            // A fixed-offset time records `:offset` and keeps it on reload.
            r#"
            t = Time.new(2007, 11, 1, 15, 25, 0, "+09:00")
            Marshal.load(Marshal.dump(t)).utc_offset
            "#,
            // Sub-microsecond nanoseconds survive via the :nano_num ivar.
            r#"
            t = Time.now
            Marshal.load(Marshal.dump(t)).nsec == t.nsec
            "#,
            // Time carrying a user ivar round-trips it, without leaking the
            // internal :offset/:zone ivars.
            r#"
            t = Time.now
            t.instance_variable_set(:@foo, "bar")
            r = Marshal.load(Marshal.dump(t))
            [r.instance_variable_get(:@foo), r.instance_variables.include?(:@zone)]
            "#,
            r#"
            Marshal.load(Marshal.dump(Time.now)).instance_variables.empty?
            "#,
            // A UTC time also keeps its nanoseconds (Utc branch of the loader).
            r#"
            t = Time.now.utc
            r = Marshal.load(Marshal.dump(t))
            [r.utc?, r.nsec == t.nsec]
            "#,
        ]);
    }

    #[test]
    fn marshal_multibyte_class_name() {
        // A class/module whose name has non-ASCII bytes is dumped with an
        // 'I' encoding wrapper (`I c … :E T`) and round-trips.
        run_test(
            r#"
            module MBSpec; end
            name = "WideあClass"
            MBSpec.const_set(name, Class.new)
            k = MBSpec.const_get(name)
            Marshal.dump(k).bytes
            "#,
        );
        run_test(
            r#"
            module MBSpec2; end
            name = "Wideあmod"
            MBSpec2.const_set(name, Module.new)
            m = MBSpec2.const_get(name)
            Marshal.load(Marshal.dump(m)).equal?(m)
            "#,
        );
    }

    #[test]
    fn marshal_compare_by_identity() {
        // A compare_by_identity hash is marked with a `C :Hash` wrapper
        // and reloads with the flag set.
        run_test(r#"Marshal.dump({a: 1}.compare_by_identity).bytes"#);
        run_test(
            r#"
            h = {a: 1}.compare_by_identity
            Marshal.load(Marshal.dump(h)).compare_by_identity?
            "#,
        );
        run_test(
            r#"
            class HCbi < Hash; end
            h = HCbi.new
            h[:a] = 1
            h.compare_by_identity
            r = Marshal.load(Marshal.dump(h))
            [r.class.to_s, r.compare_by_identity?]
            "#,
        );
    }

    #[test]
    fn marshal_class_module_ref_errors() {
        // A 'c' (class) tag naming a Module — or an 'm' tag naming a
        // Class — raises ArgumentError, as in CRuby.
        run_test_error(r#"Marshal.load("\x04\bc\vKernel")"#);
        run_test_error(r#"Marshal.load("\x04\bm\vString")"#);
    }

    #[test]
    fn marshal_object_non_ascii_ivar() {
        run_tests(&[
            // An instance-variable name with non-ASCII bytes is written as an
            // encoding-wrapped symbol key and read back through `read_symbol`.
            r#"
            o = Object.new
            ivar = "@é".dup.force_encoding("UTF-8").to_sym
            o.instance_variable_set(ivar, 1)
            Marshal.dump(o).bytes
            "#,
            r#"
            o = Object.new
            ivar = "@é".dup.force_encoding("UTF-8").to_sym
            o.instance_variable_set(ivar, 1)
            r = Marshal.load(Marshal.dump(o))
            [r.instance_variables.map(&:to_s), r.instance_variable_get(ivar)]
            "#,
        ]);
    }

    #[test]
    fn marshal_extended_nested_module() {
        // An object extended by a namespaced module round-trips (the 'e'
        // reader resolves the `::` path).
        run_test(
            r#"
            module MNs; module Ext; end; end
            o = Object.new
            o.extend(MNs::Ext)
            r = Marshal.load(Marshal.dump(o))
            r.singleton_class.include?(MNs::Ext)
            "#,
        );
        // An anonymous Range subclass cannot be dumped.
        run_test_error(r#"Marshal.dump(Class.new(Range).new(1, 2))"#);
    }

    #[test]
    fn marshal_symbol_encoding() {
        run_tests(&[
            // A UTF-8 symbol carries an encoding ivar; a binary one does not.
            r#"Marshal.dump("→".to_sym).bytes"#,
            r#"Marshal.dump("→".dup.force_encoding("binary").to_sym).bytes"#,
            r#"Marshal.dump([:"→", :"→"]).bytes"#,
            r#"Marshal.load(Marshal.dump("→".to_sym)).to_s"#,
        ]);
    }

    #[test]
    fn marshal_hash_default() {
        // A hash with a default value dumps with the '}' tag and the
        // default survives a round-trip.
        run_test(r#"Marshal.dump(Hash.new(0)).bytes"#);
        run_test(
            r#"
            h = Hash.new(7)
            h[:a] = 1
            r = Marshal.load(Marshal.dump(h))
            [r[:a], r[:missing]]
            "#,
        );
    }

    #[test]
    fn marshal_dump_anonymous_errors() {
        // Anonymous classes / modules cannot be dumped.
        run_test_error(r#"Marshal.dump(Class.new(Object).new)"#);
        run_test_error(r#"Marshal.dump(Class.new(Array).new)"#);
        run_test_error(
            r#"
            o = Object.new
            o.extend(Module.new)
            Marshal.dump(o)
            "#,
        );
    }

    #[test]
    fn marshal_freeze_subclass_with_ivars() {
        // freeze: true must freeze a built-in subclass instance that also
        // carries instance variables (the ivars are applied before the
        // freeze takes effect).
        run_test(
            r#"
            class US < String; end
            s = US.new("x")
            s.instance_variable_set(:@foo, "bar")
            r = Marshal.load(Marshal.dump(s), freeze: true)
            [r.class.to_s, r.frozen?, r.instance_variable_get(:@foo)]
            "#,
        );
    }

    #[test]
    fn marshal_nested_builtin_subclass() {
        // The 'C' (user-class) tag names its class by *qualified path*,
        // like every other tag that names one. Resolving it as a single
        // constant on Object made a nested subclass of a built-in fail to
        // load — `Marshal.load` raised `undefined class/module` on a dump
        // monoruby had just written. `ActiveSupport::SafeBuffer` is that
        // shape, so every Rails fragment cache missed on every read.
        run_test(
            r#"
            module MNs
              class MStr < String; end
              class MAry < Array; end
              class MHsh < Hash; end
            end
            s = Marshal.load(Marshal.dump(MNs::MStr.new("x")))
            a = Marshal.load(Marshal.dump(MNs::MAry.new([1, 2])))
            h = MNs::MHsh.new
            h[:k] = :v
            h2 = Marshal.load(Marshal.dump(h))
            [s.class.to_s, s, a.class.to_s, a.to_a, h2.class.to_s, h2[:k]]
            "#,
        );
        // Doubly nested, and a subclass of a subclass, both by path.
        run_test(
            r#"
            module MOuter
              module MInner
                class Deep < String; end
              end
            end
            class MSub < MOuter::MInner::Deep; end
            d = Marshal.load(Marshal.dump(MOuter::MInner::Deep.new("d")))
            u = Marshal.load(Marshal.dump(MSub.new("u")))
            [d.class.to_s, d, u.class.to_s, u]
            "#,
        );
    }

    #[test]
    fn marshal_user_class_type_mismatch() {
        // Resolving the 'C' tag's qualified path (above) made the
        // constant it names reachable again — and with it a dump whose
        // class no longer has the payload's shape, because the constant
        // was reassigned between dump and load. Retagging a Hash as an
        // Array subclass left an RValue whose class said Array over
        // storage that was a Hash, so the next `Array#size` on it read
        // the wrong union arm and aborted the process. CRuby raises
        // `ArgumentError: dump format error (user class)`; so does this.
        run_test(
            r#"
            module MSwap
              def self.set(k)
                send(:remove_const, :Swapped) if const_defined?(:Swapped, false)
                const_set(:Swapped, k)
              end
            end
            MSwap.set(Class.new(Hash))
            data = Marshal.dump(MSwap::Swapped.new)
            out = []
            [Class.new(Array), Class.new(String), Class.new].each do |k|
              MSwap.set(k)
              begin
                Marshal.load(data)
                out << :loaded
              rescue ArgumentError => e
                out << e.message
              end
            end
            out
            "#,
        );
        // The pairing the tag exists for still loads: same shape, and a
        // subclass of the payload's own class.
        run_test(
            r#"
            class MKeep < Hash; end
            h = MKeep.new
            h[:k] = :v
            r = Marshal.load(Marshal.dump(h))
            [r.class.to_s, r[:k]]
            "#,
        );
    }

    #[test]
    fn marshal_exception() {
        // Exceptions serialize as generic 'o' objects with :mesg / :bt
        // ivars (plus any user ivars) and round-trip.
        run_test(r#"Marshal.dump(Exception.new).bytes"#);
        run_test(r#"Marshal.dump(Exception.new("foo")).bytes"#);
        run_test(
            r#"
            e = RuntimeError.new("boom")
            r = Marshal.load(Marshal.dump(e))
            [r.class.to_s, r.message]
            "#,
        );
        run_test(
            r#"
            e = Exception.new("x")
            e.instance_variable_set(:@ivar, 7)
            Marshal.dump(e).bytes
            "#,
        );
        run_test(
            r#"
            e = Exception.new
            r = Marshal.load(Marshal.dump([e, e]))
            r[0].equal?(r[1])
            "#,
        );
        // Anonymous exception subclass cannot be dumped.
        run_test_error(r#"Marshal.dump(Class.new(Exception).new)"#);
    }

    #[test]
    fn marshal_singleton() {
        // An object that merely *has* a singleton class (created by calling
        // `singleton_class`, with no singleton methods or ivars) dumps as a
        // plain object.
        run_test(
            r#"
            o = Object.new
            o.singleton_class
            Marshal.dump(o).bytes
            "#,
        );
        run_test(
            r#"
            o = Object.new
            o.singleton_class
            Marshal.load(Marshal.dump(o)).class == Object
            "#,
        );
        // A singleton method makes the object undumpable.
        run_test_error(
            r#"
            o = Object.new
            def o.foo; end
            Marshal.dump(o)
            "#,
        );
        // A singleton-class instance variable likewise.
        run_test_error(
            r#"
            o = Object.new
            class << o
              @v = 1
            end
            Marshal.dump(o)
            "#,
        );
        // The singleton class itself cannot be dumped.
        run_test_error(r#"Marshal.dump(class << Object.new; self; end)"#);
        // `extend`ed modules keep dumping via the 'e' wrapper — a singleton
        // class whose methods live on an iclass is not "singleton state".
        run_test(
            r#"
            module MarshalSingletonExt; def hi; end; end
            o = Object.new
            o.extend(MarshalSingletonExt)
            Marshal.dump(o).bytes
            "#,
        );
        run_test(
            r#"
            module MarshalSingletonExt2; def hi; end; end
            o = Object.new
            o.extend(MarshalSingletonExt2)
            Marshal.load(Marshal.dump(o)).singleton_class.include?(MarshalSingletonExt2)
            "#,
        );
    }

    #[test]
    fn marshal_rational_complex() {
        run_tests(&[
            // Rational / Complex serialize via the 'U' (marshal_dump) tag and
            // round-trip through their Kernel constructors.
            r#"Marshal.dump(Rational(2, 3)).bytes"#,
            r#"Marshal.dump(Complex(2, 5)).bytes"#,
            r#"Marshal.load(Marshal.dump(Rational(2, 3)))"#,
            r#"Marshal.load(Marshal.dump(Complex(2, 5)))"#,
            r#"
            r = Rational(2, 3)
            Marshal.load(Marshal.dump([r, r]))
            "#,
        ]);
    }

    #[test]
    fn marshal_dump_string_encoding() {
        run_tests(&[
            // US-ASCII strings carry a `:E false` ivar; UTF-8 carries
            // `:E true`; binary strings carry no ivar.
            r#"Marshal.dump("abc".force_encoding("US-ASCII")).bytes"#,
            r#"Marshal.dump("abc".force_encoding("BINARY")).bytes"#,
            r#"Marshal.dump("abc").bytes"#,
            r#"
            s = Marshal.load(Marshal.dump("abc".force_encoding("US-ASCII")))
            s.encoding.to_s
            "#,
        ]);
    }

    #[test]
    fn marshal_dump_object_links() {
        run_tests(&[
            // Repeated non-immediate objects share one link slot.
            r#"
            s = "string"
            Marshal.dump([s, s]).bytes
            "#,
            r#"
            s = "abc"
            a = Marshal.load(Marshal.dump([s, s]))
            a[0].equal?(a[1])
            "#,
            r#"
            a = [1]
            arr = Marshal.load(Marshal.dump([a, a, a]))
            [arr[0].equal?(arr[1]), arr[1].equal?(arr[2])]
            "#,
        ]);
    }

    #[test]
    fn marshal_range_roundtrip() {
        // A Range reconstructed from the 'o' format should behave as a
        // real Range (responds to begin/end/exclude_end?).
        run_tests(&[
            r#"
            r = Marshal.load(Marshal.dump(1..10))
            [r.class.to_s, r.begin, r.end, r.exclude_end?]
            "#,
            r#"
            r = Marshal.load(Marshal.dump(1...10))
            [r.begin, r.end, r.exclude_end?]
            "#,
        ]);
    }

    #[test]
    fn data_define_basic() {
        // Data.define returns a class with attribute readers for each
        // given field name.
        run_test(
            r#"
            klass = Data.define(:a, :b)
            inst = klass.new(1, 2)
            [inst.a, inst.b]
            "#,
        );
        run_test(r#"Data.define.is_a?(Class)"#);
    }

    #[test]
    fn marshal_version_constants() {
        run_tests(&[
            r##"Marshal::MAJOR_VERSION"##,
            r##"Marshal::MINOR_VERSION"##,
            r##"[Marshal::MAJOR_VERSION, Marshal::MINOR_VERSION]"##,
        ]);
    }
    #[test]
    fn undumpable_receivers() {
        // A hash with a default *proc* has no wire form, and the thread
        // primitives carry native state CRuby refuses to dump — each
        // with its own wording.
        run_tests(&[
            r#"h = Hash.new { |hh, k| k }; (Marshal.dump(h) rescue [$!.class, $!.message])"#,
            r#"(Marshal.dump(Mutex.new) rescue [$!.class, $!.message])"#,
            r#"(Marshal.dump(Thread::Queue.new) rescue [$!.class, $!.message])"#,
            r#"(Marshal.dump(Thread::SizedQueue.new(1)) rescue [$!.class, $!.message])"#,
            r#"(Marshal.dump(Thread::ConditionVariable.new) rescue [$!.class, $!.message])"#,
            // A hash with a default *value* still round-trips.
            r#"h = Hash.new(7); h[:a] = 1; l = Marshal.load(Marshal.dump(h)); [l, l[:zz], l.default]"#,
            r#"l = Marshal.load(Marshal.dump({a: 1, b: [2]})); l"#,
        ]);
    }

    #[test]
    fn dump_depth_limit_and_object_table_slots() {
        // `Marshal.dump(obj, limit)`'s second argument was parsed and
        // then ignored. A fixnum too big for the 30-bit wire form goes
        // out as a bignum and — unlike a fixnum — takes a slot in the
        // object table, so every later link index shifts by one.
        // A BINARY Regexp carries no encoding ivar (and so no `I`
        // wrapper), a bare `/` payload loads back as BINARY rather than
        // US-ASCII, and both a Regexp and an ivar-carrying String take
        // their link slot *before* their ivars: without that a dump
        // holding the same Regexp twice failed to load outright, and one
        // holding a String with an object ivar loaded back with that
        // object in the String's place.
        run_test_once(
            r##"
            r = []
            h = {'one' => {'two' => {'three' => 0}}}
            [[h, 3], [[h], 4], [[], 0], [[[[]]], 1]].each do |o, l|
              begin
                Marshal.dump(o, l)
                r << :no_raise
              rescue => e
                r << [e.class, e.message]
              end
            end
            r << Marshal.dump(h, 10).bytesize
            obj = Object.new
            r << Marshal.dump([obj, obj])
            r << Marshal.dump([2**64, obj, obj])
            r << Marshal.dump([2**48, obj, obj])
            r << Marshal.dump([2**32, obj, obj])
            o = Regexp.new("".dup.force_encoding("binary"), Regexp::FIXEDENCODING)
            r << Marshal.dump(o)
            r << Marshal.load(Marshal.dump(o)).source.encoding.to_s
            so = Regexp.new("a".encode("utf-32le"))
            lo = Marshal.load(Marshal.dump(so))
            r << [lo.encoding.to_s, lo.source.bytes]
            q = /a/
            r << Marshal.load(Marshal.dump([q, q])).map(&:source)
            s = +"x"
            s.instance_variable_set(:@a, Object.new)
            l = Marshal.load(Marshal.dump([s, s]))
            r << [l[0], l[1], l[0].equal?(l[1])]
            r
            "##,
        );
    }

    #[test]
    fn load_from_a_reader_and_dump_to_a_port() {
        // `Marshal.load` took only a String: an IO — a `StringIO`, a
        // `File` — raised "no implicit conversion". CRuby accepts any
        // reader with `#getbyte` and `#read`, puts it in binary mode
        // first, and reports a stream that has nothing left with
        // `EOFError` rather than "marshal data too short". `Marshal.dump`
        // likewise calls `#binmode` on a port that has one, and a
        // `StringIO` (a T_DATA in CRuby) is not dumpable at all.
        run_test_once(
            r##"
            require 'stringio'
            r = []
            r << Marshal.load(StringIO.new(Marshal.dump("a string")))
            io = StringIO.new("\x04\b:\vsymbol")
            def io.binmode; raise "binmode"; end
            begin; Marshal.load(io); r << :no_raise; rescue => e; r << [e.class, e.message]; end
            begin
              Marshal.load(StringIO.new(""))
              r << :no_raise
            rescue => e
              r << [e.class, e.message]
            end
            [123, nil, :sym, Object.new, "", "\x04"].each do |x|
              begin; Marshal.load(x); r << :no_raise; rescue => e; r << [e.class, e.message]; end
            end
            begin; Marshal.dump(StringIO.new); r << :no_raise; rescue => e; r << [e.class, e.message]; end
            class MarshalPort
              attr_reader :binmodes
              def initialize; @binmodes = 0; @buf = +""; end
              def write(s); @buf << s; end
              def binmode; @binmodes += 1; end
            end
            w = MarshalPort.new
            r << Marshal.dump("test", w).equal?(w)
            r << w.binmodes
            class MarshalToStr; def to_str; Marshal.dump(42); end; end
            r << Marshal.load(MarshalToStr.new)
            r
            "##,
        );
    }

    #[test]
    fn load_freezing_and_data_values() {
        // A `Data` a load rebuilds is frozen (a `Struct` is not), and
        // `freeze: true` hands back *interned* Strings so two equal ones
        // are the same object. Interning must skip a String that is
        // about to become a built-in subclass instance (`'C'`) or to
        // take instance variables — it would otherwise re-class or
        // decorate an object shared out of the frozen string pool.
        run_test_once(
            r##"
            D = Data.define(:a)
            S = Struct.new(:b)
            r = []
            r << Marshal.load(Marshal.dump(D.new(1))).frozen?
            r << Marshal.load(Marshal.dump(S.new(1))).frozen?
            ob = Marshal.load(Marshal.dump(["foo" + "bar", "foobar"]), freeze: true)
            r << [ob[0].equal?(ob[1]), ob[0].frozen?]
            class US < String; end
            u = US.new("x")
            u.instance_variable_set(:@foo, "bar")
            lu = Marshal.load(Marshal.dump(u), freeze: true)
            r << [lu.class.to_s, lu.frozen?, lu.instance_variable_get(:@foo), lu]
            s = +"x"
            s.instance_variable_set(:@a, 1)
            l = Marshal.load(Marshal.dump([s, +"x"]), freeze: true)
            r << [l[0].equal?(l[1]), l[0].frozen?, l[0].instance_variable_get(:@a)]
            r << Marshal.load(Marshal.dump("bin".b), freeze: true).encoding.to_s
            r
            "##,
        );
    }

    #[test]
    fn user_defined_dump_payload_ivars() {
        // A String returned by `#_dump` may carry instance variables of
        // its own. They were dropped: only the payload's encoding ever
        // reached the wire. CRuby writes them in the same `I` block
        // (encoding first) and indexes their values in the object table
        // *before* the object itself — so a later back-reference to the
        // object is one index higher than it used to be here.
        run_test_once(
            r##"
            class MarshalDumpIvar
              def _dump(depth)
                s = +"<dump>"
                s.instance_variable_set(:@foo, "bar")
                s
              end
              def self._load(str) = new
            end
            class MarshalDumpIvarShared
              def initialize(s, v); @s = s; @v = v; end
              def _dump(depth)
                s = @s.dup
                s.instance_variable_set(:@foo, @v)
                s
              end
              def self._load(str) = new(str, nil)
            end
            class MarshalDumpPlain
              def _dump(depth) = "plain".b
              def self._load(str) = new
            end
            r = []
            a = MarshalDumpIvar.new
            r << Marshal.dump([a, a])
            value = "<foo>"
            obj = MarshalDumpIvarShared.new(+"string", value)
            r << Marshal.dump([obj, obj, value])
            # No ivars and a BINARY payload: no `I` wrapper at all.
            r << Marshal.dump(MarshalDumpPlain.new)
            r << Marshal.load(Marshal.dump(a)).class.to_s
            r
            "##,
        );
    }

    #[test]
    fn load_proc_and_object_links() {
        // `Marshal.load(src, proc)` fires the proc where an object is
        // *built*, and again for each back-reference to it — except a
        // reference to something the user protocol built (`'u'` /
        // `'U'`), which CRuby hands over once however often it occurs.
        // monoruby fired it for every occurrence of everything, so a
        // `#_dump` object appearing four times arrived four times.
        run_test_once(
            r##"
            class MProcUD
              def _dump(depth); "p".b; end
              def self._load(s); new; end
            end
            class MProcUM
              attr_reader :d
              def initialize(d = "x"); @d = d; end
              def marshal_dump; @d; end
              def marshal_load(o); @d = o; end
            end
            def tr(dump)
              n = []
              Marshal.load(dump, Proc.new { |o| n << o.class.to_s; o })
              n
            end
            r = []
            b = "x".b
            r << tr(Marshal.dump([b, b, b]))
            o = Object.new
            r << tr(Marshal.dump([o, o, o]))
            d = MProcUD.new
            r << tr(Marshal.dump([d, d, d]))
            u = MProcUM.new
            r << tr(Marshal.dump([u, u]))
            r << tr(Marshal.dump("hi"))
            r << tr(Marshal.dump([1, 2]))
            s = +"hi"
            r << tr(Marshal.dump([s, s]))
            r << tr(Marshal.dump({ k: 1 }))
            r
            "##,
        );
    }

    #[test]
    fn exception_message_encoding_and_cause() {
        // The `:mesg` field carries the message String's *own* bytes and
        // encoding, so a BINARY message dumps as a bare string (no
        // `I…:E` wrapper) and loads back BINARY — it used to be rebuilt
        // as UTF-8 in both directions. `#cause` lives in the internal
        // `/cause` slot, which the generic ivar walk hides, so it needed
        // its own field: CRuby writes `:cause` only when one is set.
        run_test_once(
            r##"
            r = []
            e = Exception.new("foo".b)
            r << Marshal.dump(e)
            r << Marshal.load(Marshal.dump(e)).message.encoding.to_s
            r << Marshal.dump(Exception.new("foo"))
            e2 = Exception.new("foo".b)
            e2.set_backtrace(["foo/bar.rb:10".b])
            r << Marshal.dump(e2)
            e3 = Exception.new("foo".b)
            e3.instance_variable_set(:@ivar, 1)
            r << Marshal.dump(e3)
            r << Marshal.dump(Exception.new)
            begin
              begin
                raise StandardError, "the cause"
              rescue StandardError
                raise RuntimeError, "the consequence"
              end
            rescue RuntimeError => ex
              l = Marshal.load(Marshal.dump(ex))
              r << [l.class.name, l.message, l.cause.class.name, l.cause.message, l.cause.cause]
            end
            r << Marshal.load(Marshal.dump(Exception.new("foo"))).cause
            r
            "##,
        );
    }

    #[test]
    fn marshal_extended_and_links() {
        run_test_once(
            r##"
            module MarshalExtMod; def ext_m = 1; end
            class MarshalExtUser
              attr_reader :seen
              def marshal_dump = :data
              def marshal_load(d) = (@seen = respond_to?(:ext_m))
            end
            r = []
            o = Marshal.load("\x04\be:\x12MarshalExtModU:\x13MarshalExtUser:\tdata")
            r << o.seen << o.is_a?(MarshalExtMod)
            t = Time.at(1_700_000_000, 123_456_789, :nsec)
            t1, t2 = Marshal.load(Marshal.dump([t, t]))
            r << t1.equal?(t2) << (t1 == t)
            r << (Marshal.load("\x04\be:\x16NonExistentModuleo:\vObject\x00") rescue [$!.class, $!.message])
            r << (Marshal.load("\x04\be:\vStringo:\vObject\x00") rescue [$!.class, $!.message])
            m = Module.new
            module m::N; end
            r << (Marshal.dump(m::N) rescue $!.message.sub(/0x\h+/, "X"))
            r << (Marshal.dump(Class.new) rescue $!.message.sub(/0x\h+/, "X"))
            r
            "##,
        );
    }

    /// `Marshal.dump` keeps what it writes, and what it is still to
    /// write, reachable until it is done: what a `marshal_dump` answers,
    /// a fresh `#backtrace`, and the rest of an object's instance
    /// variables or an Array's / a Hash's elements once a nested
    /// `marshal_dump` has taken them away. Each `marshal_dump` here
    /// collects. A freed object's id stayed in the link table, and the
    /// next one made in its cell was written as a link to it.
    #[test]
    fn marshal_dump_survives_collection_in_user_code() {
        run_test_once(
            r##"
            class MdGcA
              def initialize(n) = @n = n
              def marshal_dump = (GC.start; [@n, "s#{@n}"])
              def marshal_load(a) = @a = a
              attr_reader :a
            end
            class MdGcB
              def initialize(n) = @n = n
              def marshal_dump = (GC.start; $md_junk = Array.new(2000) { [_1] }; @n)
              def marshal_load(n) = @n = n
              def to_s = "B#{@n}"
            end
            class MdGcNested
              def initialize(n) = @n = n
              def marshal_dump = [MdGcB.new(1), "str#{@n}", MdGcB.new(2), [3, "x#{@n}"], {"k" => "v#{@n}"}]
              def marshal_load(a) = @a = a
              attr_reader :a
            end
            class MdGcTakeAway
              def initialize(&b) = @b = b
              def marshal_dump = (@b.call; GC.start; $md_junk = Array.new(2000) { "z" * 30 }; 0)
              def marshal_load(_) = nil
            end
            class MdGcErr < StandardError
              def backtrace = ["a:1", "b:2"].map { _1 + "" }
            end
            class MdGcHolder; end
            r = []
            r << Marshal.load(Marshal.dump((1..6).map { MdGcA.new(_1) })).map(&:a)
            r << Marshal.load(Marshal.dump(MdGcNested.new(99))).a.map { _1.is_a?(MdGcB) ? _1.to_s : _1 }
            r << Marshal.load(Marshal.dump(MdGcErr.new(MdGcB.new(3)))).backtrace
            h = MdGcHolder.new
            h.instance_variable_set(:@a, MdGcTakeAway.new { h.remove_instance_variable(:@b) })
            h.instance_variable_set(:@b, "bee" * 5)
            r << Marshal.load(Marshal.dump(h)).instance_variable_get(:@b)
            # CRuby refuses an Array changed while it is dumped, and writes
            # fewer pairs than it announced for such a Hash; monoruby writes
            # what they held. Either way nothing freed is read.
            arr = []
            arr << MdGcTakeAway.new { arr.clear }
            arr.concat((1..5).map { "str#{_1}" * 3 })
            r << begin
              Marshal.dump(arr)
              :dumped
            rescue RuntimeError
              :dumped
            end
            hsh = {a: MdGcTakeAway.new { hsh.clear }}
            5.times { |i| hsh["k#{i}" * 3] = "v#{i}" * 3 }
            Marshal.dump(hsh)
            r << :dumped
            r
            "##,
        );
    }

    /// `Marshal.load(source, proc)`: what the proc answers stands in for
    /// what was read — a Hash key, an object's or a String's instance
    /// variable — and stays reachable while the rest is read and the
    /// proc, which collects here, runs again.
    #[test]
    fn marshal_load_proc_results_survive_collection() {
        run_test_once(
            r##"
            class MlGcFoo
              def initialize(a, b, c) = (@a = a; @b = b; @c = c)
              attr_reader :a, :b, :c
            end
            # A String the proc gets is replaced, unless it carries
            # instance variables, whose values are then replaced.
            pr = lambda do |x|
              GC.start
              junk = Array.new(20) { "j" * 40 }
              x.is_a?(String) && x.instance_variables.empty? ? x + "!" : x
            end
            s = "str".dup
            s.instance_variable_set(:@x, "one")
            s.instance_variable_set(:@y, "two")
            h = o = t = nil
            10.times do
              h = Marshal.load(Marshal.dump({"a" => "b", "c" => "d", "e" => "f"}), pr)
              o = Marshal.load(Marshal.dump(MlGcFoo.new("x", "y", "z")), pr)
              t = Marshal.load(Marshal.dump(s), pr)
            end
            [h, [o.a, o.b, o.c], [t, t.instance_variable_get(:@x), t.instance_variable_get(:@y)]]
            "##,
        );
    }

    /// `Marshal.dump` of an exception reads its fields, then calls its
    /// `#backtrace`, which here initializes it again and collects. The
    /// fields read before stay reachable, and are what is written, as
    /// CRuby (which calls no `#backtrace`) writes them.
    #[test]
    fn marshal_dump_exception_fields_survive_reinitialize_in_backtrace() {
        run_test_once(
            r##"
            class MdBtKeyErr < KeyError
              def backtrace
                if $md_bt_reinit
                  $md_bt_reinit = false
                  send(:initialize, "m", receiver: Array.new(3) { "n" * 20 }, key: Array.new(3) { "k" * 20 })
                  GC.start
                  $md_junk = Array.new(20000) { ["j" * 30] }
                end
                super
              end
            end
            # Made in a method, so that no frame here holds the fields.
            def md_bt_key_err(i) = MdBtKeyErr.new("m", receiver: ["recv#{i}", "x"].map { _1 * 2 }, key: {"key#{i}" => [i]})
            r = []
            5.times do |i|
              $md_bt_reinit = true
              l = Marshal.load(Marshal.dump(md_bt_key_err(i)))
              r << [l.receiver, l.key, l.message]
            end
            r
            "##,
        );
    }

    /// A NameError the VM raised has its message written as a
    /// `NameError::message`. The message is read before `#backtrace`
    /// runs, together with the flags that choose that form, so a
    /// `#backtrace` that gives the exception a message of another kind
    /// cannot contradict them.
    #[test]
    fn marshal_dump_exception_message_read_before_backtrace() {
        run_test_once(
            r##"
            class NameError
              def backtrace
                if $md_bt_reinit_name
                  $md_bt_reinit_name = false
                  send(:initialize, 42)
                end
                super
              end
            end
            e = begin
              md_bt_undefined_name
            rescue NameError => ex
              ex
            end
            $md_bt_reinit_name = true
            l = Marshal.load(Marshal.dump(e))
            [l.class, l.message]
            "##,
        );
    }

    /// What an Array, a Hash or a Set held when its writing began is
    /// held until it is written, a big one's (more than
    /// `MARSHAL_SNAPSHOT_PUSH_MAX` values) by one Array: the first
    /// value's `marshal_dump` replaces the rest with copies (for the Set,
    /// takes them out of it) and collects. CRuby writes the copies (for
    /// the Set, the members it gathered before it writes any), which are
    /// equal to what was replaced.
    #[test]
    fn marshal_dump_holds_container_values_while_written() {
        run_test_once(
            r##"
            class MdGcSwap
              def initialize(&b) = @b = b
              def marshal_dump = (@b.call; GC.start; $md_junk = Array.new(2000) { "z" * 30 }; 0)
              def marshal_load(_) = nil
            end
            r = []
            [5, 300].each do |n|
              arr = [MdGcSwap.new { arr.map! { _1.is_a?(String) ? _1.dup : _1 } }]
              arr.concat((1..n).map { "a#{_1}" * 3 })
              r << Marshal.load(Marshal.dump(arr)).drop(1)
              hsh = {a: MdGcSwap.new { hsh.transform_values! { _1.is_a?(String) ? _1.dup : _1 } }}
              n.times { |i| hsh[i] = "v#{i}" * 3 }
              r << Marshal.load(Marshal.dump(hsh)).values.drop(1)
              set = Set[MdGcSwap.new { set.clear }]
              n.times { |i| set << "m#{i}" * 3 }
              r << Marshal.load(Marshal.dump(set)).grep(String)
            end
            r.map { [_1.size, _1.first, _1.last, _1.uniq.size] }
            "##,
        );
    }

    /// An object written through its `_dump` takes its link slot only
    /// after the ivars of the String `_dump` answered (CRuby's
    /// TYPE_USERDEF), so while those are written nothing but the dump
    /// holds an object a `marshal_dump` made: here one of them collects.
    /// Freed, the object's cell went to another, which was then written
    /// as a link to it.
    #[test]
    fn marshal_dump_holds_userdef_object_while_written() {
        run_test_once(
            r##"
            class MdGcCollect
              def marshal_dump = (GC.start; $md_junk = Array.new(2000) { MdGcUd.allocate }; 0)
              def marshal_load(_) = nil
            end
            class MdGcUd
              def initialize(n) = @n = n
              attr_reader :n
              def _dump(_)
                s = "ud#{@n}".dup
                s.instance_variable_set(:@g, MdGcCollect.new)
                s
              end
              def self._load(s) = new(s.to_s)
            end
            class MdGcWrap
              def initialize(n) = @n = n
              def marshal_dump = MdGcUd.new(@n)
              def marshal_load(ud) = @ud = ud
              attr_reader :ud
            end
            r = []
            3.times do
              ws = (1..6).map { MdGcWrap.new(_1) }
              r << Marshal.load(Marshal.dump(ws + ws)).map { _1.ud.n }
            end
            r.uniq
            "##,
        );
    }

    /// A Struct class's members Array is an ordinary one too, which
    /// `ObjectSpace.each_object` finds. A member's `marshal_dump` grows
    /// it, moving its buffer, while the dump walked the member names
    /// through a borrow of the old one: it read garbage and panicked
    /// (`try_symbol().unwrap()`), with no collection needed. The names
    /// are now read out before the walk. CRuby's members Array is
    /// hidden, so it grows nothing. Only the dump is compared: here the
    /// grown Array is the class's members from then on, so a load of the
    /// dump would see a struct of another size.
    #[test]
    fn marshal_dump_struct_members_grown_by_ruby() {
        run_test_once(
            r##"
            class MdGrowMembers
              def marshal_dump
                ObjectSpace.each_object(Array) do |a|
                  a.concat(Array.new(64) { :pad }) if !a.frozen? && a.size == 2 && a[0] == :a && a[1] == :b
                end
                1
              end
              def marshal_load(x) = nil
            end
            r = 3.times.map do |i|
              s = Object.const_set("MdGrowMembers#{i}", Struct.new(:a, :b))
              d = Marshal.dump(s.new(MdGrowMembers.new, "bee"))
              d.sub(/MdGrowMembers\d/, "MdGrowMembers").unpack1("H*")
            end
            r.uniq
            "##,
        );
    }

    /// The Array a big container's values are held by while it is
    /// written is an ordinary one, which `ObjectSpace.each_object` finds.
    /// The first value's `marshal_dump` grows every Array of the
    /// container's size it finds, which moves that one's buffer, and
    /// collects: the walk read the rest through a borrow of the old
    /// buffer, freed by then. CRuby has no such Array, so it grows none
    /// of its own.
    #[test]
    fn marshal_dump_snapshot_grown_by_ruby() {
        run_test_once(
            r##"
            class MdEoGrow
              def initialize(n) = @n = n
              def marshal_dump
                ObjectSpace.each_object(Array) do |a|
                  a.concat(Array.new(50000, 7)) if a.size == @n && !a.equal?($md_eo_arr) && !a.frozen?
                end
                GC.start
                $md_junk = Array.new(20000) { "j" * 30 }
                0
              end
              def marshal_load(_) = nil
            end
            r = []
            3.times do
              $md_eo_arr = [MdEoGrow.new(301)] + (1..300).map { "s#{_1}" * 3 }
              l = Marshal.load(Marshal.dump($md_eo_arr))
              r << [l.size, l[1], l[-1]]
              h = {MdEoGrow.new(302) => 1}
              150.times { |i| h["k#{i}"] = "v#{i}" }
              l = Marshal.load(Marshal.dump(h))
              r << [l.size, l.keys.last, l.values.last]
              s = Set[MdEoGrow.new(301)]
              300.times { |i| s << "m#{i}" }
              l = Marshal.load(Marshal.dump(s))
              r << [l.size, l.to_a.last]
            end
            r.uniq
            "##,
        );
    }

    /// The same Array, emptied instead, after the first value's
    /// `marshal_dump` has replaced the rest of the container's values
    /// with copies, so that only that Array held them; then it collects.
    /// The walk went on with the values it had been holding, freed by
    /// then. Now a value Ruby took out of the Array is written as nil;
    /// CRuby, which finds no such Array, writes the copies.
    #[test]
    fn marshal_dump_snapshot_emptied_by_ruby() {
        run_test_once(
            r##"
            class MdEoEmpty
              def initialize(&b) = @b = b
              def marshal_dump
                @b.call
                ObjectSpace.each_object(Array) { |a| a.clear if a.size == 301 && !a.equal?($md_eo_arr) && !a.frozen? }
                GC.start
                $md_junk = Array.new(20000) { "j" * 30 }
                0
              end
              def marshal_load(_) = nil
            end
            r = []
            3.times do
              $md_eo_arr = [MdEoEmpty.new { $md_eo_arr.map! { String === _1 ? _1.dup : _1 } }] + (1..300).map { "s#{_1}" * 3 }
              l = Marshal.load(Marshal.dump($md_eo_arr))
              r << [l.size, l.drop(1).all? { _1.nil? || (String === _1 && _1.start_with?("s")) }]
            end
            r.uniq
            "##,
        );
    }

    /// The link table and the Array a big container's values are held by
    /// are ordinary Arrays, which `ObjectSpace.each_object` finds. A
    /// `marshal_dump` freezes each and keeps a slice of it: a frozen
    /// Array is the root of the slices taken of it, which view its
    /// buffer. The dump then moved the link table's buffer as it grew,
    /// and freed the other's once the container was written, so the
    /// slices read freed memory after the collection that follows. In
    /// CRuby neither is found, and the slices stay nil.
    #[test]
    fn marshal_dump_tables_frozen_by_ruby() {
        run_test_once(
            r##"
            class MdEoFreeze
              def initialize(&b) = @b = b
              def marshal_dump
                ObjectSpace.each_object(Array) { |a| @b.call(a) if !a.frozen? && !a.equal?($md_eo_root) }
                0
              end
              def marshal_load(_) = nil
            end
            r = []
            3.times do
              $md_eo_sv = $md_eo_lv = nil
              e1 = MdEoFreeze.new { |a| ($md_eo_sv = a.freeze[0, a.size]) if a.size == 342 && a[0].equal?(e1) }
              e2 = MdEoFreeze.new { |a| ($md_eo_lv = a.freeze[0, a.size]) if a.size >= 16 && a[0].equal?($md_eo_root) }
              $md_eo_root = [e1] + (1..40).map { "s#{_1}" * 2 } + [e2] + (1..300).map { "t#{_1}" * 2 }
              size = Marshal.load(Marshal.dump($md_eo_root)).size
              GC.start
              $md_junk = Array.new(20000) { "j" * 30 }
              sv = $md_eo_sv.nil? || ($md_eo_sv.size == 342 && $md_eo_sv.all? { MdEoFreeze === _1 || String === _1 })
              lv = $md_eo_lv.nil? || $md_eo_lv.all? { _1.equal?($md_eo_root) || MdEoFreeze === _1 || String === _1 }
              r << [size, sv, lv]
            end
            r.uniq
            "##,
        );
    }

    /// `Marshal.load(source, proc)`: an answer of the proc that stands in
    /// for a Hash key is held while the value is read, whose
    /// `marshal_load` empties every Array holding such an answer that
    /// `ObjectSpace.each_object` finds, and collects. The load held the
    /// answers in one of those. An answer that is the value itself is
    /// held by the link table.
    #[test]
    fn marshal_load_holds_proc_answers_out_of_ruby_reach() {
        run_test_once(
            r##"
            class MlEoKey
              def initialize(s) = @s = s
              attr_reader :s
              def hash = @s.hash
              def eql?(o) = o.is_a?(MlEoKey) && o.s == @s
            end
            class MlEoVal
              def marshal_dump = 0
              def marshal_load(_)
                ObjectSpace.each_object(Array) { |a| a.clear if !a.frozen? && a.any? { MlEoKey === _1 } }
                GC.start
                $ml_junk = Array.new(20000) { "j" * 30 }
              end
            end
            r = []
            3.times do
              d = Marshal.dump({"a" => MlEoVal.new, "b" => MlEoVal.new})
              h = Marshal.load(d, ->(x) { String === x && x.size == 1 ? MlEoKey.new(x * 2) : x })
              r << h.keys.map { _1.is_a?(MlEoKey) ? _1.s : _1.class }
              r << Marshal.load(d, ->(x) { x }).keys
            end
            r.uniq
            "##,
        );
    }
}
