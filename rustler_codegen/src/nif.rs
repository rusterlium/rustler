use proc_macro2::{Span, TokenStream};
use quote::{quote, ToTokens};
use syn::meta::ParseNestedMeta;
use syn::punctuated::Punctuated;
use syn::token::Comma;
use syn::LitStr;

const VALID_SCHEDULE_OPTIONS: [&str; 3] = ["Normal", "DirtyCpu", "DirtyIo"];

#[derive(Default)]
pub struct NifAttributes {
    schedule: Option<LitStr>,
    custom_name: Option<LitStr>,
}

impl NifAttributes {
    pub fn parse(&mut self, meta: ParseNestedMeta) -> syn::parse::Result<()> {
        if meta.path.is_ident("schedule") {
            let schedule: LitStr = meta.value()?.parse()?;

            if VALID_SCHEDULE_OPTIONS.contains(&schedule.value().as_str()) {
                self.schedule = Some(schedule);
                Ok(())
            } else {
                Err(meta.error(format!(
                    "The schedule option is expecting one of the values: {VALID_SCHEDULE_OPTIONS:?}"
                )))
            }
        } else if meta.path.is_ident("name") {
            self.custom_name = Some(meta.value()?.parse()?);
            Ok(())
        } else {
            Err(meta.error("Unsupported nif macro attribute. Expecting schedule or name."))
        }
    }
}

pub fn transcoder_decorator(
    nif_attributes: NifAttributes,
    fun: syn::ItemFn,
    is_task: bool,
) -> TokenStream {
    let sig = &fun.sig;
    let name = &sig.ident;
    let inputs = &sig.inputs;
    let is_async = sig.asyncness.is_some();

    let flags = schedule_flag(nif_attributes.schedule);
    let function = fun.to_owned().into_token_stream();
    let arity = arity(inputs.clone(), is_task);
    let erl_func_name = nif_attributes
        .custom_name
        .map_or_else(|| name.to_string(), |n| n.value().to_string());

    if !erl_func_name.is_ascii() || erl_func_name.chars().any(|x| x.is_ascii_control()) {
        panic!("Only non-Control ASCII strings are supported as function names");
    }

    if is_async {
        // Async NIFs are an unstable feature. They are only available when the
        // consuming crate is built with the `rustler_unstable` cfg flag set (e.g.
        // `RUSTFLAGS="--cfg rustler_unstable"`) alongside a runtime backend feature
        // such as `tokio-rt`. Emit a clear error rather than a cryptic missing-symbol
        // error when the flag is absent.
        let unstable_guard = quote! {
            #[cfg(not(rustler_unstable))]
            const _: () = compile_error!(
                "async NIFs are an unstable rustler feature; build with \
                 `RUSTFLAGS=\"--cfg rustler_unstable\"` and enable a runtime backend \
                 feature (e.g. `tokio-rt`) to use them"
            );
        };

        let generated = if is_task {
            // #[rustler::task] - message-based async NIF
            generate_task(
                erl_func_name,
                name,
                flags,
                arity,
                function,
                inputs.clone(),
                &sig.output,
            )
        } else {
            // #[rustler::nif] async - cooperative yielding NIF
            generate_yielding_nif(
                erl_func_name,
                name,
                flags,
                arity,
                function,
                inputs.clone(),
                &sig.output,
            )
        };

        quote! {
            #unstable_guard
            #generated
        }
    } else {
        generate_nif(erl_func_name, name, flags, arity, function, inputs.clone())
    }
}

fn generate_nif(
    erl_func_name: String,
    name: &syn::Ident,
    flags: TokenStream,
    arity: u32,
    function: TokenStream,
    inputs: Punctuated<syn::FnArg, Comma>,
) -> TokenStream {
    let decoded_terms = extract_inputs(inputs.clone());
    let argument_names = create_function_params(inputs);

    quote! {
        rustler::codegen_runtime::inventory::submit!(
            rustler::Nif {
                name: concat!(#erl_func_name, "\0").as_ptr()
                    as *const rustler::codegen_runtime::c_char,
                arity: #arity,
                flags: #flags as rustler::codegen_runtime::c_uint,
                raw_func: {
                    unsafe extern "C" fn nif_func(
                        nif_env: *mut rustler::sys::ErlNifEnv,
                        argc: rustler::codegen_runtime::c_int,
                        argv: *const rustler::sys::ErlNifTerm
                    ) -> rustler::sys::ErlNifTerm {
                        let lifetime = ();
                        let env = rustler::Env::new(&lifetime, nif_env);

                        let terms = std::slice::from_raw_parts(argv, argc as usize)
                            .iter()
                            .map(|term| rustler::Term::new(env, *term))
                            .collect::<Vec<rustler::Term>>();

                        fn wrapper<'a>(
                            env: rustler::Env<'a>,
                            args: &[rustler::Term<'a>]
                        ) -> rustler::codegen_runtime::NifReturned {
                            let result: std::thread::Result<_> =
                                std::panic::catch_unwind(move || {
                                    #decoded_terms
                                    #function
                                    Ok(#name(#argument_names))
                                });

                            rustler::codegen_runtime::handle_nif_result(
                                result, env
                            )
                        }
                        wrapper(env, &terms).apply(env)
                    }
                    nif_func
                }
            }
        );
    }
}

fn generate_task(
    erl_func_name: String,
    name: &syn::Ident,
    flags: TokenStream,
    arity: u32,
    function: TokenStream,
    inputs: Punctuated<syn::FnArg, Comma>,
    return_type: &syn::ReturnType,
) -> TokenStream {
    // Check if first parameter is Channel<Request, Response>
    // and extract the types if present
    let channel_info = inputs.first().and_then(|arg| {
        if let syn::FnArg::Typed(typed) = arg {
            if let syn::Type::Path(syn::TypePath { path, .. }) = &*typed.ty {
                let segment = path.segments.last()?;
                if segment.ident == "Channel" {
                    // Return the full type for generating Channel::new
                    return Some(typed.ty.clone());
                }
            }
        }
        None
    });

    let uses_channel = channel_info.is_some();

    let decoded_terms_async = extract_inputs_for_async(inputs.clone(), return_type);
    // The channel is bound to a name that arguments cannot shadow
    let argument_names = if uses_channel {
        let others = create_function_params(inputs.into_iter().skip(1).collect());
        quote! { __rustler_channel, #others }
    } else {
        create_function_params(inputs)
    };

    // Determine the Channel type to use
    let channel_type = if let Some(ty) = channel_info {
        // Use the type from the function signature
        ty
    } else {
        // Default to Channel<(), Response> where Response is the return type
        let response_type = match return_type {
            syn::ReturnType::Type(_, ty) => ty.clone(),
            syn::ReturnType::Default => {
                panic!("Async tasks must have an explicit return type");
            }
        };
        syn::parse_quote! { rustler::runtime::Channel<(), #response_type> }
    };

    // Tasks with a Channel call `finish()` themselves, others send their return value
    let body = if uses_channel {
        quote! { let _ = #name(#argument_names).await; }
    } else {
        quote! {
            let value = #name(#argument_names).await;
            __rustler_channel.finish(value);
        }
    };

    quote! {
        // Define the original async function at module level
        #function

        // Submit the NIF wrapper to inventory
        rustler::codegen_runtime::inventory::submit!(
            rustler::Nif {
                name: concat!(#erl_func_name, "\0").as_ptr()
                    as *const rustler::codegen_runtime::c_char,
                arity: #arity,
                flags: #flags as rustler::codegen_runtime::c_uint,
                raw_func: {
                    unsafe extern "C" fn nif_func(
                        nif_env: *mut rustler::sys::ErlNifEnv,
                        argc: rustler::codegen_runtime::c_int,
                        argv: *const rustler::sys::ErlNifTerm
                    ) -> rustler::sys::ErlNifTerm {
                        let lifetime = ();
                        let env = rustler::Env::new(&lifetime, nif_env);

                        let terms = std::slice::from_raw_parts(argv, argc as usize)
                            .iter()
                            .map(|term| rustler::Term::new(env, *term))
                            .collect::<Vec<rustler::Term>>();

                        fn wrapper<'a>(
                            env: rustler::Env<'a>,
                            args: &[rustler::Term<'a>]
                        ) -> rustler::codegen_runtime::NifReturned {
                            // Arguments may be named `env`
                            let __rustler_env = env;
                            let result = std::panic::catch_unwind(move || {
                                #decoded_terms_async

                                // Tasks without a Channel parameter use one to tag their result
                                let (__rustler_sender, __rustler_channel): (_, #channel_type) =
                                    rustler::runtime::Channel::new(__rustler_env.pid());

                                rustler::runtime::start_task(__rustler_env, __rustler_sender, async move {
                                    #body
                                })
                            });

                            rustler::codegen_runtime::handle_nif_result(result.map(Ok), env)
                        }
                        wrapper(env, &terms).apply(env)
                    }
                    nif_func
                }
            }
        );
    }
}

fn generate_yielding_nif(
    erl_func_name: String,
    name: &syn::Ident,
    flags: TokenStream,
    arity: u32,
    function: TokenStream,
    inputs: Punctuated<syn::FnArg, Comma>,
    return_type: &syn::ReturnType,
) -> TokenStream {
    // Extract inputs for async functions (similar to generate_task)
    let decoded_terms = extract_inputs_for_async(inputs.clone(), return_type);
    let argument_names = create_function_params(inputs);

    quote! {
        // Define the original async function at module level
        #function

        // Submit the NIF wrapper to inventory
        rustler::codegen_runtime::inventory::submit!(
            rustler::Nif {
                name: concat!(#erl_func_name, "\0").as_ptr()
                    as *const rustler::codegen_runtime::c_char,
                arity: #arity,
                flags: #flags as rustler::codegen_runtime::c_uint,
                raw_func: {
                    unsafe extern "C" fn nif_func(
                        nif_env: *mut rustler::sys::ErlNifEnv,
                        argc: rustler::codegen_runtime::c_int,
                        argv: *const rustler::sys::ErlNifTerm
                    ) -> rustler::sys::ErlNifTerm {
                        let lifetime = ();
                        let env = rustler::Env::new(&lifetime, nif_env);

                        let terms = std::slice::from_raw_parts(argv, argc as usize)
                            .iter()
                            .map(|term| rustler::Term::new(env, *term))
                            .collect::<Vec<rustler::Term>>();

                        fn wrapper<'a>(
                            env: rustler::Env<'a>,
                            args: &[rustler::Term<'a>]
                        ) -> rustler::codegen_runtime::NifReturned {
                            let result: std::thread::Result<_> =
                                std::panic::catch_unwind(move || {
                                    // Decode all arguments before creating the future
                                    #decoded_terms

                                    // Call yielding_nif_run with the async function call
                                    rustler::runtime::yielding_nif_run(env, async move {
                                        #name(#argument_names).await
                                    })
                                });

                            match result {
                                Ok(nif_returned) => nif_returned,
                                Err(_) => rustler::codegen_runtime::NifReturned::BadArg,
                            }
                        }
                        wrapper(env, &terms).apply(env)
                    }
                    nif_func
                }
            }
        );
    }
}

fn schedule_flag(schedule: Option<LitStr>) -> TokenStream {
    let mut tokens = TokenStream::new();

    let flag = schedule.map_or("Normal".into(), |lit_str| lit_str.value());
    let flag_ident = syn::Ident::new(&flag, Span::call_site());

    tokens.extend(quote! { rustler::SchedulerFlags::#flag_ident });
    tokens
}

fn extract_inputs(inputs: Punctuated<syn::FnArg, Comma>) -> TokenStream {
    let mut tokens = TokenStream::new();
    let mut idx: usize = 0;

    for item in inputs.iter() {
        if let syn::FnArg::Typed(ref typed) = item {
            let name = &typed.pat;

            match &*typed.ty {
                syn::Type::Reference(typ) => {
                    let decoder = quote! {
                        let #name: #typ = match args[#idx].decode() {
                            Ok(value) => value,
                            Err(err) => return Err(err)
                        };
                    };

                    tokens.extend(decoder);
                }
                syn::Type::Path(syn::TypePath { path, .. }) => {
                    let typ = &typed.ty;
                    let ident = path.segments.last().unwrap().ident.to_string();

                    match ident.as_ref() {
                        "Env" => {
                            continue;
                        }
                        "Term" => {
                            let arg = quote! {
                                let #name: #typ = args[#idx];
                            };

                            tokens.extend(arg);
                        }
                        _ => {
                            let decoder = quote! {
                                let #name: #typ = match args[#idx].decode() {
                                    Ok(value) => value,
                                    Err(err) => return Err(err)
                                };
                            };

                            tokens.extend(decoder);
                        }
                    }
                }
                syn::Type::Tuple(typ) => {
                    let decoder = quote! {
                        let #name: #typ = match args[#idx].decode() {
                            Ok(value) => value,
                            Err(err) => return Err(err)
                        };
                    };

                    tokens.extend(decoder);
                }
                other => {
                    panic!("unsupported input given: {other:?}");
                }
            }
        } else {
            panic!("unsupported input given: {:?}", stringify!(&item));
        };
        idx += 1;
    }

    tokens
}

fn create_function_params(inputs: Punctuated<syn::FnArg, Comma>) -> TokenStream {
    let mut tokens = TokenStream::new();

    for item in inputs.iter() {
        let name = if let syn::FnArg::Typed(ref typed) = item {
            &typed.pat
        } else {
            panic!("unsupported input given: {:?}", stringify!(&item));
        };

        tokens.extend(quote!(#name,));
    }

    tokens
}

fn arity(inputs: Punctuated<syn::FnArg, Comma>, is_task: bool) -> u32 {
    let mut arity: u32 = 0;

    for (i, item) in inputs.iter().enumerate() {
        if let syn::FnArg::Typed(ref typed) = item {
            if let syn::Type::Path(syn::TypePath { path, .. }) = &*typed.ty {
                let ident = path.segments.last().unwrap().ident.to_string();

                // Env, and the Channel of a task, are not passed from Elixir
                if i == 0 && (ident == "Env" || (is_task && ident == "Channel")) {
                    continue;
                }

                if ident == "Env" {
                    panic!("Env must be the first argument in NIF functions");
                }
            };
        } else {
            panic!("unsupported input given: {:?}", stringify!(&item));
        };
        arity += 1;
    }

    arity
}

fn extract_inputs_for_async(
    inputs: Punctuated<syn::FnArg, Comma>,
    return_type: &syn::ReturnType,
) -> TokenStream {
    let mut tokens = TokenStream::new();
    let mut args_offset = 0;

    // Check if first parameter is Channel (determines if explicit return type is required)
    let has_channel = inputs
        .first()
        .and_then(|arg| {
            if let syn::FnArg::Typed(typed) = arg {
                if let syn::Type::Path(syn::TypePath { path, .. }) = &*typed.ty {
                    return path.segments.last().map(|s| s.ident == "Channel");
                }
            }
            None
        })
        .unwrap_or(false);

    // Validate that async tasks have an explicit return type (unless they have a Channel parameter)
    if !has_channel && matches!(return_type, syn::ReturnType::Default) {
        panic!("Async tasks must have an explicit return type");
    }

    for (param_idx, item) in inputs.iter().enumerate() {
        if let syn::FnArg::Typed(ref typed) = item {
            let name = &typed.pat;
            let typ = &typed.ty;

            match &**typ {
                syn::Type::Path(syn::TypePath { path, .. }) => {
                    let ident = path.segments.last().unwrap().ident.to_string();

                    // Special case: Channel<Request, Response> as first parameter
                    if param_idx == 0 && ident == "Channel" {
                        // Channel is already created by wrapper, just pass it through
                        // No need to decode from args, and it doesn't consume an arg slot
                        args_offset = 1; // Don't consume an arg slot
                        continue;
                    }

                    // Async functions cannot take Env or Term parameters
                    if ident == "Env" || ident == "Term" {
                        panic!(
                            "Async NIFs cannot accept '{}' parameters. \
                            All arguments must be decodable types that can be moved into the async task.",
                            ident
                        );
                    }

                    let args_idx = param_idx - args_offset;
                    let decoder = quote! {
                        let #name: #typ = match args[#args_idx].decode() {
                            Ok(value) => value,
                            Err(_) => return rustler::codegen_runtime::NifReturned::BadArg
                        };
                    };

                    tokens.extend(decoder);
                }
                syn::Type::Reference(_) => {
                    panic!(
                        "Async NIFs cannot accept reference parameters. \
                        All arguments must be owned types that can be moved into the async task."
                    );
                }
                syn::Type::Tuple(typ) => {
                    let args_idx = param_idx - args_offset;
                    let decoder = quote! {
                        let #name: #typ = match args[#args_idx].decode() {
                            Ok(value) => value,
                            Err(_) => return rustler::codegen_runtime::NifReturned::BadArg
                        };
                    };

                    tokens.extend(decoder);
                }
                other => {
                    panic!("unsupported async input type: {other:?}");
                }
            }
        } else {
            panic!("unsupported input given: {:?}", stringify!(&item));
        };
    }

    tokens
}
