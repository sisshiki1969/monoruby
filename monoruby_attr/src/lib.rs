use proc_macro::TokenStream;
use proc_macro2::Ident;
use quote::{__private::Span, quote};
use syn::{ItemFn, ItemImpl, ItemStruct, parse_macro_input, parse_quote};

/// How a declared argument of a builtin body is taken from its frame.
enum ArgKind {
    /// `x: Value`: a required positional.
    Required,
    /// `x: i64`: a required positional, through `Value::num2long`.
    RequiredI64,
    /// `x: Option<Value>`: an optional positional.
    Optional,
    /// `x: Option<i64>`: an optional positional, through `Value::num2long`.
    OptionalI64,
    /// `#[rest] x: Array`: the rest parameter.
    Rest,
    /// `#[kw] x: Option<Value>`: a keyword parameter named like `x`
    /// (`#[kw(name)] x` for another name).
    Kw,
    /// `#[kw_rest] x: Option<Value>`: the keyword rest parameter (`**kw`).
    KwRest,
    /// `#[variadic] x: &[Value]`: any number of positionals past the
    /// required ones, in fixed slots with an overflow, so that a call
    /// builds no rest Array (`BuiltinDef::variadic`).
    Variadic,
}

struct DeclaredArg {
    name: Ident,
    kind: ArgKind,
    /// The keyword's name for a `#[kw]` argument.
    kw_name: String,
}

/// The arguments a builtin body declares after the four standard
/// parameters (`vm`, `globals`, `lfp`, `pc`), in order, with the
/// `#[rest]` / `#[kw]` markers taken off the function. `Err` is a
/// compile error to report.
fn declared_args(ast: &mut ItemFn) -> Result<Vec<DeclaredArg>, syn::Error> {
    let mut args = vec![];
    for input in ast.sig.inputs.iter_mut().skip(4) {
        let syn::FnArg::Typed(pt) = input else {
            return Err(syn::Error::new_spanned(
                input,
                "a builtin body takes no `self`",
            ));
        };
        let name = match &*pt.pat {
            syn::Pat::Ident(id) => id.ident.clone(),
            other => {
                return Err(syn::Error::new_spanned(
                    other,
                    "a declared builtin argument must be a plain name",
                ));
            }
        };
        let mut marker = None;
        let mut kw_name = None;
        let mut bad_attr = None;
        pt.attrs.retain(|a| {
            if ["rest", "kw", "kw_rest", "variadic"]
                .iter()
                .any(|m| a.path().is_ident(m))
            {
                marker = a.path().get_ident().map(|i| i.to_string());
                // `#[kw(name)]`: the keyword's name, when it differs from
                // the variable's.
                if let syn::Meta::List(_) = &a.meta {
                    match a.parse_args::<Ident>() {
                        Ok(id) => kw_name = Some(id),
                        Err(e) => bad_attr = Some(e),
                    }
                }
                false
            } else {
                true
            }
        });
        if let Some(e) = bad_attr {
            return Err(e);
        }
        let ty = pt.ty.clone();
        let ty = quote!(#ty).to_string().replace(' ', "");
        let kind = match (marker.as_deref(), ty.as_str()) {
            (None, "Value") => ArgKind::Required,
            (None, "i64") => ArgKind::RequiredI64,
            (None, "Option<Value>") => ArgKind::Optional,
            (None, "Option<i64>") => ArgKind::OptionalI64,
            (Some("rest"), "Array") => ArgKind::Rest,
            (Some("kw"), "Option<Value>") => ArgKind::Kw,
            (Some("kw_rest"), "Option<Value>") => ArgKind::KwRest,
            (Some("variadic"), "&[Value]") => ArgKind::Variadic,
            _ => {
                return Err(syn::Error::new_spanned(
                    &pt.ty,
                    "a declared builtin argument is `Value`, `i64`, `Option<Value>`, \
                     `Option<i64>`, `#[rest] Array`, `#[variadic] &[Value]`, \
                     `#[kw] Option<Value>` or `#[kw_rest] Option<Value>`",
                ));
            }
        };
        let kw_name = kw_name.unwrap_or_else(|| name.clone()).to_string();
        let kw_name = kw_name.strip_prefix("r#").unwrap_or(&kw_name).to_string();
        args.push(DeclaredArg {
            name,
            kind,
            kw_name,
        });
    }
    Ok(args)
}

/// The shim that takes the declared arguments of *inner* out of the
/// frame, and the `<NAME>_SIG` constant that registers the builtin with
/// the parameters they make up (`builtin_sig`), as visible as the body.
fn declared_args_shim(
    base_name: &Ident,
    inner: &Ident,
    vis: &syn::Visibility,
    args: &[DeclaredArg],
) -> Result<(Ident, proc_macro2::TokenStream), syn::Error> {
    let mut lets = vec![];
    let mut names = vec![];
    let mut min = 0usize;
    let mut max = 0usize;
    let mut rest = false;
    let mut variadic = false;
    let mut kw = vec![];
    let mut kw_rest = false;
    for arg in args {
        let name = &arg.name;
        let positional_after = |what: &str| {
            syn::Error::new_spanned(name, format!("a positional argument cannot follow {what}"))
        };
        if kw_rest {
            return Err(syn::Error::new_spanned(
                name,
                "`#[kw_rest]` is the last argument",
            ));
        }
        // A variadic body has `VARIADIC_CAP` positional slots and the
        // overflow before its keywords.
        let slot = if variadic {
            let k = kw.len();
            quote!(crate::executor::frame::VARIADIC_CAP + 1 + #k)
        } else {
            let k = max + rest as usize + kw.len();
            quote!(#k)
        };
        if variadic && !matches!(arg.kind, ArgKind::Kw | ArgKind::KwRest) {
            return Err(positional_after("`#[variadic]`"));
        }
        match arg.kind {
            ArgKind::Required | ArgKind::RequiredI64 => {
                if max != min {
                    return Err(syn::Error::new_spanned(
                        name,
                        "a required argument cannot follow an optional one",
                    ));
                }
                if rest || !kw.is_empty() {
                    return Err(positional_after("`#[rest]` or `#[kw]`"));
                }
                min += 1;
                max += 1;
            }
            ArgKind::Optional | ArgKind::OptionalI64 => {
                if rest || !kw.is_empty() {
                    return Err(positional_after("`#[rest]` or `#[kw]`"));
                }
                max += 1;
            }
            ArgKind::Rest => {
                if rest || !kw.is_empty() {
                    return Err(syn::Error::new_spanned(
                        name,
                        "`#[rest]` comes once, before any `#[kw]`",
                    ));
                }
                rest = true;
            }
            ArgKind::Variadic => {
                if max != min || rest || !kw.is_empty() {
                    return Err(syn::Error::new_spanned(
                        name,
                        "`#[variadic]` follows the required arguments alone",
                    ));
                }
                variadic = true;
            }
            ArgKind::Kw => kw.push(arg.kw_name.clone()),
            ArgKind::KwRest => kw_rest = true,
        }
        lets.push(match arg.kind {
            ArgKind::Required => quote!(let #name = lfp.arg(#slot);),
            ArgKind::RequiredI64 => quote!(let #name = lfp.arg(#slot).num2long(vm, globals)?;),
            ArgKind::Optional | ArgKind::Kw | ArgKind::KwRest => {
                quote!(let #name = lfp.try_arg(#slot);)
            }
            ArgKind::OptionalI64 => quote!(
                let #name = match lfp.try_arg(#slot) {
                    Some(v) => Some(v.num2long(vm, globals)?),
                    None => None,
                };
            ),
            ArgKind::Rest => quote!(let #name = lfp.arg(#slot).as_array();),
            ArgKind::Variadic => quote!(let #name = lfp.variadic_args();),
        });
        names.push(if let ArgKind::Variadic = arg.kind {
            quote!(&#name[#min..])
        } else {
            quote!(#name)
        });
    }
    let max = if variadic {
        quote!(crate::executor::frame::VARIADIC_CAP)
    } else {
        quote!(#max)
    };
    let shim = Ident::new(&format!("__{}_args", base_name), Span::call_site());
    let base = base_name.to_string();
    let sig_name = Ident::new(
        &format!(
            "{}_SIG",
            base.strip_prefix("r#").unwrap_or(&base).to_uppercase()
        ),
        Span::call_site(),
    );
    let tokens = quote! {
        #[inline(always)]
        fn #shim(
            vm: &mut Executor,
            globals: &mut Globals,
            lfp: Lfp,
            pc: BytecodePtr,
        ) -> Result<Value> {
            #(#lets)*
            #inner(vm, globals, lfp, pc, #(#names),*)
        }

        /// The parameters this builtin's body declares, for `builtin_sig`.
        #[allow(dead_code)]
        #vis const #sig_name: crate::globals::BuiltinSig = crate::globals::BuiltinSig {
            address: #base_name,
            min: #min,
            max: #max,
            rest: #rest || #variadic,
            kw: &[#(#kw),*],
            kw_rest: #kw_rest,
            variadic: #variadic,
        };
    };
    Ok((shim, tokens))
}

#[proc_macro_attribute]
pub fn monoruby_builtin(_attr: TokenStream, item: TokenStream) -> TokenStream {
    builtin_tokens(parse_macro_input!(item as ItemFn)).into()
}

/// What `#[monoruby_builtin]` makes of the body *ast*: the body itself
/// (renamed `__<name>`), the shim and `<NAME>_SIG` of its declared
/// arguments, and the extern wrapper; or the compile error that a wrong
/// declaration is.
fn builtin_tokens(mut ast: ItemFn) -> proc_macro2::TokenStream {
    let base_name = ast.sig.ident.clone();
    let func_name = format!("__{}", base_name);
    let wrapped = Ident::new(&func_name, Span::call_site());
    ast.sig.ident = wrapped.clone();
    let args = match declared_args(&mut ast) {
        Ok(args) => args,
        Err(e) => return e.to_compile_error(),
    };
    // With declared arguments, the extern wrapper calls a shim that takes
    // them out of the frame and hands them to the body.
    let (callee, shim) = if args.is_empty() {
        (wrapped.clone(), quote!())
    } else {
        match declared_args_shim(&base_name, &wrapped, &ast.vis, &args) {
            Ok((shim_name, tokens)) => (shim_name, tokens),
            Err(e) => return e.to_compile_error(),
        }
    };

    let ast2: ItemFn = parse_quote!(
        #[allow(improper_ctypes_definitions)]
        pub extern "C" fn #base_name(
            vm: &mut Executor,
            globals: &mut Globals,
            lfp: Lfp,
            pc: BytecodePtr,
        ) -> Option<Value> {
            // A panic that escapes a builtin would have to unwind back
            // through JIT-assembled frames that carry no unwind info, so
            // the unwinder would abort anyway. Don't pay the per-call
            // `catch_unwind` cost — instead, the process-wide panic hook
            // installed at startup prints diagnostics before abort.
            match #callee(vm, globals, lfp, pc) {
                Ok(val) => Some(val),
                Err(mut err) => {
                    if let MonorubyErrKind::MethodReturn(val, target_lfp) = err.kind() && lfp == *target_lfp {
                        return Some(*val);
                    }
                    // Attach this builtin's frame to the backtrace, rendered
                    // at its call site the way CRuby records C frames — for
                    // errors originating here (`Array#fetch` raising
                    // IndexError) and errors propagating through (a block
                    // this builtin invoked raised). The helper hides the
                    // raise machinery and invocation trampolines. A
                    // `TracePoint` on `:raise` is told here as well.
                    crate::builtins::kernel::push_builtin_trace(vm, globals, &mut err, lfp.func_id());
                    vm.set_error(err);
                    if globals.trace.events & crate::builtins::tracepoint::event::RAISE != 0 {
                        crate::builtins::tracepoint::builtin_raised(vm, globals, lfp.func_id());
                    }
                    None
                }
            }
        }
    );
    quote! {
        #ast

        #shim

        #ast2
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn expand(f: ItemFn) -> String {
        builtin_tokens(f).to_string()
    }

    fn error_of(f: ItemFn) -> String {
        let out = expand(f);
        assert!(out.contains("compile_error"), "{out}");
        out
    }

    #[test]
    fn no_declared_arguments() {
        let out = expand(parse_quote!(
            fn f(
                vm: &mut Executor,
                globals: &mut Globals,
                lfp: Lfp,
                pc: BytecodePtr,
            ) -> Result<Value> {
                Ok(lfp.arg(0))
            }
        ));
        assert!(out.contains("fn __f"), "{out}");
        assert!(!out.contains("F_SIG"), "{out}");
    }

    #[test]
    fn every_kind() {
        let out = expand(parse_quote!(
            pub(crate) fn probe(
                vm: &mut Executor,
                globals: &mut Globals,
                lfp: Lfp,
                pc: BytecodePtr,
                a: Value,
                b: i64,
                c: Option<Value>,
                d: Option<i64>,
                #[rest] e: Array,
                #[kw] f: Option<Value>,
                #[kw(r#in)] g: Option<Value>,
            ) -> Result<Value> {
                Ok(a)
            }
        ));
        let out = out.replace(' ', "");
        for want in [
            "fn__probe_args(",
            "pub(crate)constPROBE_SIG",
            "min:2usize",
            "max:4usize",
            "rest:true",
            "kw:&[\"f\",\"in\"]",
            "leta=lfp.arg(0usize);",
            "letb=lfp.arg(1usize).num2long(vm,globals)?;",
            "letc=lfp.try_arg(2usize);",
            "lete=lfp.arg(4usize).as_array();",
            "letg=lfp.try_arg(6usize);",
        ] {
            assert!(out.contains(want), "{want} in {out}");
        }
        // The markers are taken off the body.
        assert!(!out.contains("#[rest]"), "{out}");
    }

    #[test]
    fn variadic_and_kw_rest() {
        let out = expand(parse_quote!(
            fn probe(
                vm: &mut Executor,
                globals: &mut Globals,
                lfp: Lfp,
                pc: BytecodePtr,
                a: Value,
                #[variadic] more: &[Value],
                #[kw] k: Option<Value>,
                #[kw_rest] kr: Option<Value>,
            ) -> Result<Value> {
                Ok(a)
            }
        ));
        let out = out.replace(' ', "");
        for want in [
            "leta=lfp.arg(0usize);",
            "letmore=lfp.variadic_args();",
            "letk=lfp.try_arg(crate::executor::frame::VARIADIC_CAP+1+0usize);",
            "letkr=lfp.try_arg(crate::executor::frame::VARIADIC_CAP+1+1usize);",
            "__probe(vm,globals,lfp,pc,a,&more[1usize..],k,kr)",
            "max:crate::executor::frame::VARIADIC_CAP",
            "kw_rest:true",
            "variadic:true",
        ] {
            assert!(out.contains(want), "{want} in {out}");
        }
        let out = expand(parse_quote!(
            fn probe(
                vm: &mut Executor,
                globals: &mut Globals,
                lfp: Lfp,
                pc: BytecodePtr,
                a: Option<Value>,
                #[kw_rest] kr: Option<Value>,
            ) -> Result<Value> {
                Ok(a)
            }
        ));
        let out = out.replace(' ', "");
        assert!(out.contains("letkr=lfp.try_arg(1usize);"), "{out}");
    }

    #[test]
    fn wrong_declarations() {
        for (f, msg) in [
            (
                parse_quote!(
                    fn f(vm: V, globals: G, lfp: L, pc: P, x: String) -> R {}
                ),
                "a declared builtin argument is",
            ),
            (
                parse_quote!(
                    fn f(vm: V, globals: G, lfp: L, pc: P, (x, y): (Value, Value)) -> R {}
                ),
                "must be a plain name",
            ),
            (
                parse_quote!(
                    fn f(vm: V, globals: G, lfp: L, pc: P, #[kw(1)] x: Option<Value>) -> R {}
                ),
                "expected identifier",
            ),
            (
                parse_quote!(
                    fn f(vm: V, globals: G, lfp: L, pc: P, x: Option<Value>, y: Value) -> R {}
                ),
                "a required argument cannot follow an optional one",
            ),
            (
                parse_quote!(
                    fn f(vm: V, globals: G, lfp: L, pc: P, #[rest] x: Array, y: Value) -> R {}
                ),
                "a positional argument cannot follow",
            ),
            (
                parse_quote!(
                    fn f(
                        vm: V,
                        globals: G,
                        lfp: L,
                        pc: P,
                        #[kw] x: Option<Value>,
                        y: Option<Value>,
                    ) -> R {
                    }
                ),
                "a positional argument cannot follow",
            ),
            (
                parse_quote!(
                    fn f(
                        vm: V,
                        globals: G,
                        lfp: L,
                        pc: P,
                        #[rest] x: Array,
                        #[rest] y: Array,
                    ) -> R {
                    }
                ),
                "comes once, before any",
            ),
            (
                parse_quote!(
                    fn f(
                        vm: V,
                        globals: G,
                        lfp: L,
                        pc: P,
                        #[kw_rest] x: Option<Value>,
                        #[kw] y: Option<Value>,
                    ) -> R {
                    }
                ),
                "is the last argument",
            ),
            (
                parse_quote!(
                    fn f(vm: V, globals: G, lfp: L, pc: P, #[variadic] x: &[Value], y: Value) -> R {
                    }
                ),
                "cannot follow `#[variadic]`",
            ),
            (
                parse_quote!(
                    fn f(
                        vm: V,
                        globals: G,
                        lfp: L,
                        pc: P,
                        x: Option<Value>,
                        #[variadic] y: &[Value],
                    ) -> R {
                    }
                ),
                "follows the required arguments alone",
            ),
        ] {
            let out = error_of(f);
            assert!(out.contains(msg), "{msg} in {out}");
        }
        let mut f: ItemFn = parse_quote!(
            fn f(vm: V, globals: G, lfp: L, pc: P, x: Value) -> R {}
        );
        f.sig.inputs.push(parse_quote!(&self));
        let out = error_of(f);
        assert!(out.contains("takes no `self`"), "{out}");
    }
}

/// Generate a Value-wrapper object type deref-ing to its `*Inner`.
///
/// `#[monoruby_object(write_barrier)]` makes the generated `DerefMut`
/// run the generational GC bulk write barrier *before* handing out
/// `&mut Inner`. Recording the (old) parent in the remembered set ahead
/// of the stores is conservative and sound: the entry is kept until the
/// next minor GC scans it. This gives a type-level guarantee that a
/// mutable inner reference cannot be obtained through the wrapper
/// without the barrier; only the wrapper's own inherent methods (same
/// module as the private raw accessor) can store with the cheaper
/// precise barrier.
#[proc_macro_attribute]
pub fn monoruby_object(attr: TokenStream, item: TokenStream) -> TokenStream {
    let barrier = attr.to_string().trim() == "write_barrier";
    let ast = parse_macro_input!(item as ItemStruct);
    let base = ast.ident.clone();
    let inner = Ident::new(&format!("{base}Inner"), Span::call_site());
    let as_ref = Ident::new(
        &format!("as_{}_inner", base.to_string().to_lowercase()),
        Span::call_site(),
    );
    let as_ref_mut = Ident::new(
        &format!("as_{}_inner_mut", base.to_string().to_lowercase()),
        Span::call_site(),
    );
    //let objkind = Ident::new(&base.to_string().to_uppercase(), Span::call_site());

    let auto_deref: ItemImpl = parse_quote!(
        impl std::ops::Deref for #base {
            type Target = #inner;
            fn deref(&self) -> &Self::Target {
                unsafe { self.0.#as_ref() }
            }
        }
    );

    let auto_deref_mut: ItemImpl = if barrier {
        parse_quote!(
            impl std::ops::DerefMut for #base {
                fn deref_mut(&mut self) -> &mut Self::Target {
                    // Conservative pre-store barrier: any mutable access
                    // through the wrapper records an old parent in the
                    // remembered set (single header-bit test when young).
                    self.0.write_barrier_bulk();
                    unsafe { self.0.#as_ref_mut() }
                }
            }
        )
    } else {
        parse_quote!(
            impl std::ops::DerefMut for #base {
                fn deref_mut(&mut self) -> &mut Self::Target {
                    unsafe { self.0.#as_ref_mut() }
                }
            }
        )
    };

    /*let auto_from: ItemImpl = parse_quote!(
        impl std::convert::From<Value> for #base {
            fn from(v: Value) -> Self {
                assert_eq!(ObjKind::#objkind, v.rvalue().ty());
                Self(v)
            }
        }

    );*/

    let r#gen = quote! {
        #[repr(transparent)]
        #[derive(Debug, Clone, Copy)]
        #ast

        #auto_deref
        #auto_deref_mut
        //#auto_from

        impl std::convert::Into<Value> for #base {
            fn into(self) -> Value {
                self.0
            }
        }

        impl alloc::GC<RValue> for #base {
            fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
                self.0.mark(alloc)
            }
        }

        impl #base {
            pub fn new_unchecked(val: Value) -> Self{
                #base(val)
            }

            pub fn as_ptr(self) -> *mut RValue {
                self.0.id() as _
            }

            pub fn as_val(self) -> Value {
                self.0
            }
        }
    };

    r#gen.into()
}
