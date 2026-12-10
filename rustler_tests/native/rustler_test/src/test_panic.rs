use rustler::{Decoder, Encoder, Env, Term};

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
    fn decode(_term: Term<'a>) -> rustler::NifResult<Self> {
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

struct DropPanicking;

impl Encoder for DropPanicking {
    fn encode<'a>(&self, env: Env<'a>) -> Term<'a> {
        0i32.encode(env)
    }
}

impl Drop for DropPanicking {
    fn drop(&mut self) {
        panic!("panic in drop!");
    }
}

static LONG_ATOM: &str = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";

#[rustler::nif]
pub fn panic_in_error_atom() -> Result<i32, rustler::Error> {
    Err(rustler::Error::Atom(LONG_ATOM))
}

#[rustler::nif]
pub fn panic_in_error_raise_atom() -> Result<i32, rustler::Error> {
    Err(rustler::Error::RaiseAtom(LONG_ATOM))
}

#[rustler::nif]
pub fn panic_in_error_term_encode() -> Result<i32, rustler::Error> {
    Err(rustler::Error::Term(Box::new(Panicking)))
}

#[rustler::nif]
pub fn panic_in_error_raise_term_encode() -> Result<i32, rustler::Error> {
    Err(rustler::Error::RaiseTerm(Box::new(Panicking)))
}

#[rustler::nif]
pub fn panic_in_return_drop() -> DropPanicking {
    DropPanicking
}

#[rustler::nif]
pub fn panic_in_error_term_drop() -> Result<i32, rustler::Error> {
    Err(rustler::Error::Term(Box::new(DropPanicking)))
}

#[rustler::nif]
pub fn panic_in_payload_drop() -> i32 {
    std::panic::panic_any(DropPanicking)
}

struct EncodeAndDropPanicking;

impl Encoder for EncodeAndDropPanicking {
    fn encode<'a>(&self, _env: Env<'a>) -> Term<'a> {
        panic!("panic in encode!");
    }
}

impl Drop for EncodeAndDropPanicking {
    fn drop(&mut self) {
        panic!("panic in drop after encode panic!");
    }
}

#[rustler::nif]
pub fn panic_in_encode_and_drop() -> EncodeAndDropPanicking {
    EncodeAndDropPanicking
}

#[rustler::nif]
pub fn panic_in_error_term_encode_and_drop() -> Result<i32, rustler::Error> {
    Err(rustler::Error::Term(Box::new(EncodeAndDropPanicking)))
}
