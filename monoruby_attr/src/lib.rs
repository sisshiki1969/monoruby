use proc_macro::TokenStream;
use proc_macro2::Ident;
use quote::{__private::Span, quote};
use syn::{ItemFn, ItemImpl, ItemStruct, parse_macro_input, parse_quote};

#[proc_macro_attribute]
pub fn monoruby_builtin(_attr: TokenStream, item: TokenStream) -> TokenStream {
    let mut ast = parse_macro_input!(item as ItemFn);
    let base_name = ast.sig.ident.clone();
    let func_name = format!("__{}", base_name);
    let wrapped = Ident::new(&func_name, Span::call_site());
    ast.sig.ident = wrapped.clone();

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
            match #wrapped(vm, globals, lfp, pc) {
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
    let r#gen = quote! {
        #ast

        #ast2
    };

    r#gen.into()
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
