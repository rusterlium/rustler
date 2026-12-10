use std::io::Write;
use std::panic;

use rustler::types::binary::{Binary, NewBinary, OwnedBinary};
use rustler::{Env, Error, NifResult, Term};

#[rustler::nif]
pub fn make_shorter_subbinary(binary: Binary) -> NifResult<Binary> {
    let length: usize = binary.as_slice().len();
    binary.make_subbinary(1, length - 2)
}

#[rustler::nif]
pub fn parse_integer(string: &str) -> NifResult<i64> {
    std::str::FromStr::from_str(string).map_err(|_| Error::BadArg)
}

#[rustler::nif]
pub fn binary_new(env: Env) -> Binary {
    let mut binary = OwnedBinary::new(4);
    binary.as_mut_slice().write_all(&[1, 2, 3, 4]).unwrap();
    binary.release(env)
}

#[rustler::nif]
pub fn owned_binary_new() -> OwnedBinary {
    let mut binary = OwnedBinary::new(4);
    binary.as_mut_slice().write_all(&[1, 2, 3, 4]).unwrap();
    binary
}

#[rustler::nif]
pub fn new_binary_new(env: Env) -> Binary {
    let mut binary = NewBinary::new(env, 4);
    binary.as_mut_slice().write_all(&[1, 2, 3, 4]).unwrap();
    binary.into()
}

#[rustler::nif]
pub fn new_binary_from_iter(env: Env) -> Binary {
    let binary = NewBinary::from_iter(env, vec![1, 2, 3, 4].into_iter());
    binary.into()
}

#[rustler::nif]
pub fn owned_binary_from_iter(env: Env) -> Binary {
    let binary = OwnedBinary::from_iter(vec![1, 2, 3, 4].into_iter());
    binary.release(env)
}

#[rustler::nif]
pub fn unowned_to_owned<'a>(env: Env<'a>, binary: Binary<'a>) -> NifResult<Binary<'a>> {
    // Do nothing and suppress panic message. From https://stackoverflow.com/a/35559417
    panic::set_hook(Box::new(|_info| {}));

    let mut copied = binary.to_owned();
    copied.as_mut_slice()[0] = 1;
    Ok(copied.release(env))
}

#[rustler::nif]
pub fn realloc_shrink(env: Env) -> Binary {
    let mut binary = OwnedBinary::new(8);
    binary
        .as_mut_slice()
        .write_all(&[1, 2, 3, 4, 5, 6, 7, 8])
        .unwrap();
    if !binary.realloc(4) {
        panic!("Realloc failed");
    }
    binary.release(env)
}

#[rustler::nif]
pub fn realloc_grow(env: Env) -> Binary {
    let mut binary = OwnedBinary::new(4);
    binary.as_mut_slice().write_all(&[1, 2, 3, 4]).unwrap();
    binary.realloc_or_copy(5);
    binary.as_mut_slice()[4] = 5;
    binary.release(env)
}

#[rustler::nif]
pub fn encode_string() -> (String, &'static str) {
    ("first".to_string(), "second")
}

#[rustler::nif]
pub fn decode_iolist(binary: Term) -> NifResult<Binary> {
    binary.decode_as_binary()
}

#[rustler::nif]
pub fn first_four_bytes_of_iolist<'a>(term: Term<'a>) -> Binary<'a> {
    let bin = Binary::from_iolist(term).unwrap();
    let sub = bin.make_subbinary(0, 4).unwrap();
    sub
}

#[rustler::nif]
pub fn array_into_binary() -> OwnedBinary {
    [1, 2, 3].into()
}

#[rustler::nif]
pub fn vec_into_binary() -> OwnedBinary {
    vec![1, 2, 3].into()
}

#[rustler::nif]
pub fn slice_into_binary() -> OwnedBinary {
    [1, 2, 3][..].into()
}

#[rustler::nif]
pub fn str_into_binary() -> OwnedBinary {
    "foobar".into()
}

#[rustler::nif]
pub fn string_into_binary() -> OwnedBinary {
    String::from("foobar").into()
}

#[rustler::nif]
pub fn binary_from_str() -> OwnedBinary {
    OwnedBinary::from("foobar")
}

struct LyingExactIter {
    items: std::vec::IntoIter<u8>,
    reported_len: usize,
}

impl Iterator for LyingExactIter {
    type Item = u8;
    fn next(&mut self) -> Option<u8> {
        self.items.next()
    }
}

impl ExactSizeIterator for LyingExactIter {
    fn len(&self) -> usize {
        self.reported_len
    }
}

#[rustler::nif]
pub fn owned_binary_new_zeroed() -> OwnedBinary {
    let mut dirty = OwnedBinary::new(256);
    dirty.as_mut_slice().fill(0xAA);
    drop(dirty);
    OwnedBinary::new(256)
}

#[rustler::nif]
pub fn owned_binary_realloc_zeroed() -> OwnedBinary {
    let mut bin = OwnedBinary::new(256);
    bin.as_mut_slice().fill(0xBB);
    assert!(bin.realloc(4));
    assert!(bin.realloc(16));
    bin
}

#[rustler::nif]
pub fn new_binary_new_zeroed(env: Env) -> Binary {
    NewBinary::new(env, 256).into()
}

#[rustler::nif]
pub fn new_binary_from_short_exact_iter(env: Env) -> Binary {
    let iter = LyingExactIter {
        items: vec![1, 2, 3].into_iter(),
        reported_len: 16,
    };
    NewBinary::from_iter(env, iter).into()
}

#[rustler::nif]
pub fn new_binary_from_long_exact_iter(env: Env) -> Binary {
    let iter = LyingExactIter {
        items: vec![1, 2, 3, 4, 5].into_iter(),
        reported_len: 2,
    };
    NewBinary::from_iter(env, iter).into()
}

#[rustler::nif]
pub fn owned_binary_new_uninit() -> OwnedBinary {
    let src = [9u8, 8, 7, 6];
    let mut bin = unsafe { OwnedBinary::new_uninit(src.len()) };
    unsafe { std::ptr::copy_nonoverlapping(src.as_ptr(), bin.as_mut_ptr(), src.len()) };
    bin
}
