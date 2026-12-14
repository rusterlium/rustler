use rustler::{Decoder, Encoder, Env, Error, NifResult, Term};

#[rustler::nif]
pub fn panic_in_nif() -> i32 {
    panic!("panic!")
}

struct Panicking;

impl Encoder for Panicking {
    fn encode<'a>(&self, _env: Env<'a>) -> Term<'a> {
        panic!("panic in encode!")
    }
}

impl<'a> Decoder<'a> for Panicking {
    fn decode(_term: Term<'a>) -> NifResult<Self> {
        panic!("panic in decode!")
    }
}

#[rustler::nif]
pub fn panic_in_encode() -> Panicking {
    Panicking
}

#[rustler::nif]
pub fn panic_in_decode(_p: Panicking) -> i32 {
    0
}

fn overlong_atom() -> &'static str {
    std::str::from_utf8(&[b'a'; 256]).unwrap()
}

#[rustler::nif]
pub fn panic_in_error_atom() -> NifResult<()> {
    Err(Error::Atom(overlong_atom()))
}

#[rustler::nif]
pub fn panic_in_error_raise_atom() -> NifResult<()> {
    Err(Error::RaiseAtom(overlong_atom()))
}

#[rustler::nif]
pub fn panic_in_error_term_encode() -> NifResult<()> {
    Err(Error::Term(Box::new(Panicking)))
}

#[rustler::nif]
pub fn panic_in_error_raise_term_encode() -> NifResult<()> {
    Err(Error::RaiseTerm(Box::new(Panicking)))
}
