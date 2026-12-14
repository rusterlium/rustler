use crate::codegen_runtime::{NifReturnable, NifReturned};
use crate::types::atom;
use crate::{Atom, Encoder, Env};
use std::fmt;
use std::panic::{catch_unwind, AssertUnwindSafe};

/// Represents usual errors that can happen in a nif. This enables you
/// to return an error from anywhere, even places where you don't have
/// an Env available.
pub enum Error {
    /// Returned when the NIF has been called with the wrong number or type of
    /// arguments.
    BadArg,
    /// Encodes the string into an atom and returns it from the NIF.
    Atom(&'static str),
    RaiseAtom(&'static str),
    RaiseTerm(Box<dyn Encoder>),
    /// Encodes an arbitrary Boxed Encoder and returns `{:error, term}` from
    /// the NIF. Very useful for returning descriptive, context-full errors.
    Term(Box<dyn Encoder>),
}

unsafe impl NifReturnable for Error {
    unsafe fn into_returned(self, env: Env) -> NifReturned {
        let encode = || match &self {
            Error::BadArg => Ok(NifReturned::BadArg),
            Error::Atom(name) => {
                Atom::from_str(env, name).map(|atom| NifReturned::Term(atom.as_c_arg()))
            }
            Error::RaiseAtom(name) => {
                Atom::from_str(env, name).map(|atom| NifReturned::Raise(atom.as_c_arg()))
            }
            Error::RaiseTerm(term) => Ok(NifReturned::Raise(term.encode(env).as_c_arg())),
            Error::Term(term) => {
                let error_tuple = (atom::error(), term.encode(env)).encode(env);
                Ok(NifReturned::Term(error_tuple.as_c_arg()))
            }
        };

        // A boxed Encoder need not be RefUnwindSafe. We never reuse it after a panic.
        match catch_unwind(AssertUnwindSafe(encode)) {
            Ok(Ok(returned)) => returned,
            _ => NifReturned::Raise(atom::nif_panicked().as_c_arg()),
        }
    }
}

impl fmt::Debug for Error {
    fn fmt(&self, fmt: &mut fmt::Formatter) -> Result<(), fmt::Error> {
        match self {
            Error::BadArg => write!(fmt, "{{error, badarg}}"),
            Error::Atom(ref s) => write!(fmt, "{{error, {s}}}"),
            Error::RaiseAtom(ref s) => write!(fmt, "throw({s})"),
            Error::RaiseTerm(_) => write!(fmt, "throw(<term>)"),
            Error::Term(_) => write!(fmt, "{{error, {{:error, <term>}}}}"),
        }
    }
}
