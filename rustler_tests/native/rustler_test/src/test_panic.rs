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

struct PanickingDrop<T>(T);

impl<T: Encoder> Encoder for PanickingDrop<T> {
    fn encode<'a>(&self, env: Env<'a>) -> Term<'a> {
        self.0.encode(env)
    }
}

impl<T> Drop for PanickingDrop<T> {
    fn drop(&mut self) {
        panic!("panic in drop!");
    }
}

#[rustler::nif]
pub fn panic_in_return_drop() -> PanickingDrop<i32> {
    PanickingDrop(42)
}

#[rustler::nif]
pub fn panic_in_error_term_drop() -> rustler::NifResult<()> {
    Err(rustler::Error::Term(Box::new(PanickingDrop(42))))
}

#[rustler::nif]
pub fn panic_in_payload_drop() -> i32 {
    std::panic::panic_any(PanickingDrop(42))
}

#[rustler::nif]
pub fn panic_in_encode_and_drop() -> PanickingDrop<Panicking> {
    PanickingDrop(Panicking)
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
