//! Functions used by runtime generated code. Should not be used.

use std::any::Any;
use std::ffi::CString;
use std::fmt;
use std::panic::{catch_unwind, AssertUnwindSafe, UnwindSafe};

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

fn drop_panic_payload(payload: Box<dyn Any + Send>) {
    let try_drop = |payload| catch_unwind(AssertUnwindSafe(|| drop(payload)));
    if let Err(recursive) = try_drop(payload).or_else(try_drop) {
        // Both the original and nested payloads panicked in Drop. Another
        // attempt could repeat this indefinitely.
        std::mem::forget(recursive);
    }
}

pub(crate) fn catch_unwind_and_drop<T>(f: impl FnOnce() -> T + UnwindSafe) -> Option<T> {
    catch_unwind(f).map_err(drop_panic_payload).ok()
}

fn nif_panicked() -> NifReturned {
    NifReturned::Raise(atom::nif_panicked().as_c_arg())
}

unsafe impl<T> NifReturnable for T
where
    T: crate::Encoder + std::panic::RefUnwindSafe,
{
    unsafe fn into_returned(self, env: Env) -> NifReturned {
        // Borrow self so its destructor runs after any encoder panic is caught.
        catch_unwind_and_drop(|| NifReturned::Term(self.encode(env).as_c_arg()))
            .unwrap_or_else(nif_panicked)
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
    catch_unwind_and_drop(|| function(env, load_info)).map_or(1, |x| i32::from(!x))
}

pub fn handle_nif_result<T>(
    result: std::thread::Result<Result<T, crate::error::Error>>,
    env: Env,
) -> NifReturned
where
    T: NifReturnable,
{
    match result {
        // This outer boundary also covers dropping the return value. The
        // result is consumed here, so we never reuse it after a panic.
        Ok(res) => catch_unwind_and_drop(AssertUnwindSafe(|| unsafe { res.into_returned(env) }))
            .unwrap_or_else(nif_panicked),
        Err(payload) => match payload.downcast::<NifReturned>() {
            Ok(returned) => NifReturned::Term(unsafe { returned.apply(env) }),
            Err(payload) => {
                drop_panic_payload(payload);
                nif_panicked()
            }
        },
    }
}

#[cfg(test)]
mod tests {
    use super::catch_unwind_and_drop;
    use std::panic::panic_any;
    use std::sync::Arc;

    #[test]
    fn releases_the_payload_from_a_panicking_destructor() {
        struct PanickingDrop(Arc<()>);

        impl Drop for PanickingDrop {
            fn drop(&mut self) {
                panic_any(self.0.clone());
            }
        }

        let value = Arc::new(());
        let payload = PanickingDrop(value.clone());
        assert_eq!(catch_unwind_and_drop(|| panic_any(payload)), None);
        assert_eq!(Arc::strong_count(&value), 1);
    }

    #[test]
    fn stops_if_dropping_a_payload_panics_recursively() {
        struct Recursive;

        impl Drop for Recursive {
            fn drop(&mut self) {
                panic_any(Recursive);
            }
        }

        assert_eq!(catch_unwind_and_drop(|| panic_any(Recursive)), None);
    }
}
