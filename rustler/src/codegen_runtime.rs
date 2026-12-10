//! Functions used by runtime generated code. Should not be used.

use std::ffi::CString;
use std::fmt;

use crate::sys::{enif_make_badarg, enif_raise_exception, enif_schedule_nif};
use crate::types::atom;
use crate::{Encoder, Env, OwnedBinary, Term};

// Re-export of inventory
pub use inventory;

// Re-export of resource registration
pub use crate::resource::Registration as ResourceRegistration;

// Names used by the `rustler::init!` macro or other generated code.
pub use crate::sys::{c_char, c_int, c_uint, c_void};

pub use crate::sys::{
    internal_set_symbols, internal_write_symbols, DynNifCallbacks, ErlNifEntry, ErlNifEnv,
    ErlNifFunc, ErlNifTerm,
};

pub unsafe trait NifReturnable {
    unsafe fn into_returned(self, env: Env) -> NifReturned;
}

fn drop_panic_payload(payload: Box<dyn std::any::Any + Send>) {
    if let Err(nested) = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        drop(payload);
    })) {
        std::mem::forget(nested);
    }
}

pub(crate) fn catch_unwind_or_drop<F, R>(f: F) -> Option<R>
where
    F: FnOnce() -> R,
{
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)) {
        Ok(value) => Some(value),
        Err(payload) => {
            drop_panic_payload(payload);
            None
        }
    }
}

fn nif_panicked() -> NifReturned {
    let term = atom::nif_panicked().as_c_arg();
    NifReturned::Raise(term)
}

pub(crate) fn convert_or_panicked<T>(
    value: T,
    encode: impl FnOnce(&T) -> NifReturned,
) -> NifReturned {
    let encoded = catch_unwind_or_drop(|| encode(&value));
    let dropped = catch_unwind_or_drop(move || drop(value)).is_some();
    match (encoded, dropped) {
        (Some(returned), true) => returned,
        _ => nif_panicked(),
    }
}

unsafe impl<T> NifReturnable for T
where
    T: crate::Encoder + std::panic::RefUnwindSafe,
{
    unsafe fn into_returned(self, env: Env) -> NifReturned {
        convert_or_panicked(self, |value| {
            NifReturned::Term(value.encode(env).as_c_arg())
        })
    }
}

unsafe impl<T> NifReturnable for Result<T, crate::error::Error>
where
    T: NifReturnable,
{
    unsafe fn into_returned(self, env: Env) -> NifReturned {
        match self {
            Ok(inner) => inner.into_returned(env),
            Err(inner) => inner.into_returned(env),
        }
    }
}

unsafe impl NifReturnable for OwnedBinary {
    unsafe fn into_returned(self, env: Env) -> NifReturned {
        NifReturned::Term(self.release(env).encode(env).as_c_arg())
    }
}

pub enum NifReturned {
    Term(ErlNifTerm),
    Raise(ErlNifTerm),
    BadArg,
    Reschedule {
        fun_name: CString,
        flags: crate::schedule::SchedulerFlags,
        fun: unsafe extern "C" fn(*mut ErlNifEnv, i32, *const ErlNifTerm) -> ErlNifTerm,
        args: Vec<ErlNifTerm>,
    },
}

impl NifReturned {
    pub unsafe fn apply(self, env: Env) -> ErlNifTerm {
        match self {
            NifReturned::Term(inner) => inner,
            NifReturned::BadArg => enif_make_badarg(env.as_c_arg()),
            NifReturned::Raise(inner) => enif_raise_exception(env.as_c_arg(), inner),
            NifReturned::Reschedule {
                fun_name,
                flags,
                fun,
                args,
            } => enif_schedule_nif(
                env.as_c_arg(),
                fun_name.as_ptr() as *const c_char,
                flags as i32,
                fun,
                args.len() as i32,
                args.as_ptr(),
            ),
        }
    }
}

impl fmt::Debug for NifReturned {
    fn fmt(&self, fmt: &mut fmt::Formatter) -> Result<(), fmt::Error> {
        match self {
            NifReturned::BadArg => write!(fmt, "{{error, badarg}}"),
            NifReturned::Term(ref s) => write!(fmt, "{{ok, {s}}}"),
            NifReturned::Raise(ref s) => write!(fmt, "throw({s})"),
            NifReturned::Reschedule { .. } => write!(fmt, "reschedule()"),
        }
    }
}

/// # Unsafe
///
/// This takes arguments, including raw pointers, that must be correct.
pub unsafe fn handle_nif_init_call<'a>(
    function: for<'b> fn(Env<'b>, Term<'b>) -> bool,
    env: Env<'a>,
    load_info: Term<'a>,
) -> c_int {
    catch_unwind_or_drop(|| function(env, load_info)).map_or(1, |x| i32::from(!x))
}

pub fn handle_nif_result<T>(
    result: std::thread::Result<Result<T, crate::error::Error>>,
    env: Env,
) -> NifReturned
where
    T: NifReturnable,
{
    unsafe {
        match result {
            Ok(res) => catch_unwind_or_drop(move || match res {
                Ok(res) => NifReturnable::into_returned(res, env),
                Err(err) => NifReturnable::into_returned(err, env),
            })
            .unwrap_or_else(nif_panicked),
            Err(err) => match err.downcast::<NifReturned>() {
                Ok(ty) => NifReturned::Term(ty.apply(env)),
                Err(payload) => {
                    drop_panic_payload(payload);
                    nif_panicked()
                }
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::catch_unwind_or_drop;

    struct DropBomb;
    impl Drop for DropBomb {
        fn drop(&mut self) {
            panic!("drop bomb");
        }
    }

    struct RecursiveDropBomb;
    impl Drop for RecursiveDropBomb {
        fn drop(&mut self) {
            std::panic::panic_any(RecursiveDropBomb);
        }
    }

    #[test]
    fn catches_panicking_drop_of_panic_payload() {
        assert_eq!(catch_unwind_or_drop(|| 42), Some(42));
        assert_eq!(
            catch_unwind_or_drop(|| std::panic::panic_any(DropBomb)),
            None
        );
        assert_eq!(
            catch_unwind_or_drop(|| std::panic::panic_any(RecursiveDropBomb)),
            None
        );
    }
}
