//! Safe wrappers around Erlang binaries.
//!
//! Rustler provides three binary types: [`Binary`], [`NewBinary`] and
//! [`OwnedBinary`]. All represent a contiguous region `u8`s, and they all use
//! the Erlang allocator. The primary difference between them is their ownership
//! semantics.
//!
//! The _owned_ in `OwnedBinary` refers to the fact that it owns the binary it
//! wraps. The _owner_ of an `OwnedBinary` is free to modify its contents. Ownership
//! lasts until it is dropped or consumed by converting it into a regular
//! `Binary`. An `OwnedBinary` cannot be copied or cloned and is thus always moved.
//!
//! The `Binary` type is an immutable shared-reference to a binary. `Binary`s are
//! cheap to copy: all copies of a `Binary` point to the original `Binary`'s
//! data. Additionally, a `Binary`'s lifetime is tied to that of the NIF's [`Env`],
//! preventing outstanding references to the data after a NIF returns.
//!
//! `NewBinary` is a way of creating a `Binary` without going via `OwnedBinary`.
//! This can improve performance, since `NewBinary`s can be allocated on the
//! heap if they are small. Unlike `OwnedBinary`, `NewBinary`s lifetime is tied
//! to that of the NIF's [`Env`]. `NewBinary` must be converted to a `Binary`
//! or directly to a `Term` before it can be passed to Erlang.
//!
//! # Examples
//!
//! Constructing an `OwnedBinary`:
//!
//! ```no_run
//! # use rustler::OwnedBinary;
//! {
//!     let mut bin = OwnedBinary::new(5);
//!     bin.as_mut_slice().copy_from_slice("hello".as_bytes());
//! } // <- `bin` is dropped here
//! ```
//!
//! The following NIF takes a binary as its only parameter and returns a new binary
//! where each element is exclusive-or'ed with a constant:
//!
//! ```no_run
//! # use rustler::{Env, OwnedBinary, Binary, NifResult};
//! #[rustler::nif]
//! fn xor_example<'a>(env: Env<'a>, bin: Binary<'a>) -> NifResult<Binary<'a>> {
//!     let mut owned: OwnedBinary = bin.to_owned();
//!     for byte in owned.as_mut_slice() {
//!         *byte ^= 0xAA;
//!     }
//!
//!     // Ownership of `owned`'s data is transferred to `env` on the
//!     // following line, so no additional heap allocations are incurred.
//!     Ok(Binary::from_owned(owned, env))
//! }
//! ```
//!
//! Newly allocated bytes in `OwnedBinary` and `NewBinary`, as well as trailing
//! bytes added when growing an `OwnedBinary` with [`OwnedBinary::realloc`] or
//! [`OwnedBinary::realloc_or_copy`], are zero-initialized. To skip zeroing when
//! overwriting the entire allocation through [`OwnedBinary::as_mut_ptr`], use
//! the unsafe [`OwnedBinary::new_uninit`] constructor.
//!
//! [`Binary`]: struct.Binary.html
//! [`Env`]: ../../env/struct.Env.html
//! [`OwnedBinary`]: struct.OwnedBinary.html

use crate::{
    alloc::array_layout,
    sys::{
        enif_alloc_binary, enif_inspect_binary, enif_inspect_iolist_as_binary, enif_make_binary,
        enif_make_new_binary, enif_make_sub_binary, enif_realloc_binary, enif_release_binary,
        ErlNifBinary,
    },
    Decoder, Encoder, Env, Error, NifResult, Term,
};
use std::{
    alloc::handle_alloc_error,
    borrow::{Borrow, BorrowMut},
    hash::{Hash, Hasher},
    mem::MaybeUninit,
    ops::{Deref, DerefMut},
    ptr, slice,
};

unsafe fn alloc(size: usize) -> ErlNifBinary {
    let mut binary = MaybeUninit::zeroed();
    let success = enif_alloc_binary(size, binary.as_mut_ptr());
    if success == 0 {
        handle_alloc_error(array_layout::<u8>(size));
    }
    binary.assume_init()
}

unsafe fn realloc(binary: &mut ErlNifBinary, size: usize) -> bool {
    let success = enif_realloc_binary(binary, size);
    success != 0
}

unsafe fn new_binary(env: Env, size: usize) -> (*mut u8, Term) {
    if size > usize::MAX / 8 {
        handle_alloc_error(array_layout::<u8>(size));
    }
    let mut term = MaybeUninit::uninit();
    let buf = enif_make_new_binary(env.as_c_arg(), size, term.as_mut_ptr());
    if buf.is_null() {
        handle_alloc_error(array_layout::<u8>(size));
    }
    (buf, Term::new(env, term.assume_init()))
}

/// An mutable smart-pointer to an Erlang binary.
///
/// See [module-level doc](index.html) for more information.
pub struct OwnedBinary(ErlNifBinary);

impl OwnedBinary {
    pub unsafe fn from_raw(inner: ErlNifBinary) -> OwnedBinary {
        OwnedBinary(inner)
    }

    /// Allocates a new zero-initialized `OwnedBinary` with size `size`.
    ///
    /// Use [`OwnedBinary::new_uninit`] to skip zero-filling when overwriting every byte via
    /// [`OwnedBinary::as_mut_ptr`].
    pub fn new(size: usize) -> OwnedBinary {
        let mut bin = unsafe { Self::new_uninit(size) };
        if size > 0 {
            // Safety: `alloc(size)` succeeded for `size` writable bytes.
            unsafe { ptr::write_bytes(bin.as_mut_ptr(), 0, size) };
        }
        bin
    }

    /// Allocates a new `OwnedBinary` with size `size` without initializing its bytes.
    ///
    /// # Safety
    ///
    /// All `size` bytes are uninitialized until written. Initialize every byte through
    /// [`OwnedBinary::as_mut_ptr`] before calling any method that creates a `&[u8]` or `&mut [u8]`
    /// reference (including `as_slice`, `as_mut_slice`, `Deref`, `DerefMut`, `Borrow`,
    /// `BorrowMut`, `Hash`, and `PartialEq`), before resizing with `realloc` or `realloc_or_copy`,
    /// or before handing the binary to Erlang via [`OwnedBinary::release`] or
    /// [`Binary::from_owned`].
    pub unsafe fn new_uninit(size: usize) -> OwnedBinary {
        OwnedBinary(alloc(size))
    }

    /// Returns a raw mutable pointer to the binary's buffer.
    pub fn as_mut_ptr(&mut self) -> *mut u8 {
        self.0.data
    }

    /// Copies `src`'s data into a new `OwnedBinary`.
    pub fn from_unowned(src: &Binary) -> OwnedBinary {
        Self::from_slice(src)
    }

    /// Copies `data`'s contents into a new `OwnedBinary`.
    pub fn from_slice(data: &[u8]) -> Self {
        let mut bin = unsafe { Self::new_uninit(data.len()) };
        if !data.is_empty() {
            // Safety: `bin` owns a fresh allocation of `data.len()` writable bytes.
            unsafe { ptr::copy_nonoverlapping(data.as_ptr(), bin.as_mut_ptr(), data.len()) };
        }
        bin
    }

    /// Attempts to reallocate `self` with the new size.
    ///
    /// When `size` exceeds the current length, the newly added bytes are zero-initialized.
    ///
    /// # Errors
    ///
    /// If reallocation fails, `false` is returned. Data remains intact on error.
    #[must_use]
    pub fn realloc(&mut self, size: usize) -> bool {
        let old_size = self.0.size;
        let ok = unsafe { realloc(&mut self.0, size) };
        if ok && size > old_size {
            // Safety: reallocation grew the buffer to `size` writable bytes.
            unsafe { ptr::write_bytes(self.0.data.add(old_size), 0, size - old_size) };
        }
        ok
    }

    /// Attempts to reallocate `self` with the new size.
    ///
    /// If reallocation fails, a new binary is allocated and the existing contents are copied
    /// (truncated to `size` when shrinking). Any newly added bytes when growing are
    /// zero-initialized.
    pub fn realloc_or_copy(&mut self, size: usize) {
        if !self.realloc(size) {
            let mut new = OwnedBinary::new(size);
            let copy_len = self.len().min(size);
            new.as_mut_slice()[..copy_len].copy_from_slice(&self.as_slice()[..copy_len]);
            *self = new;
        }
    }

    /// Extracts a slice containing the entire binary.
    pub fn as_slice(&self) -> &[u8] {
        unsafe { ::std::slice::from_raw_parts(self.0.data, self.0.size) }
    }

    /// Extracts a mutable slice of the entire binary.
    pub fn as_mut_slice(&mut self) -> &mut [u8] {
        unsafe { ::std::slice::from_raw_parts_mut(self.0.data, self.0.size) }
    }

    /// Consumes `self` and returns an immutable `Binary`.
    ///
    /// This method is the mirror of [`Binary::from_owned`], and they can be used
    /// interchangeably.
    ///
    /// [`Binary::from_owned`]: struct.Binary.html#method.from_owned
    pub fn release(self, env: Env) -> Binary {
        Binary::from_owned(self, env)
    }
}

impl Borrow<[u8]> for OwnedBinary {
    fn borrow(&self) -> &[u8] {
        self.as_slice()
    }
}
impl BorrowMut<[u8]> for OwnedBinary {
    fn borrow_mut(&mut self) -> &mut [u8] {
        self.as_mut_slice()
    }
}
impl Deref for OwnedBinary {
    type Target = [u8];
    fn deref(&self) -> &[u8] {
        self.as_slice()
    }
}
impl DerefMut for OwnedBinary {
    fn deref_mut(&mut self) -> &mut [u8] {
        self.as_mut_slice()
    }
}
impl Hash for OwnedBinary {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.as_slice().hash(state);
    }
}
impl PartialEq for OwnedBinary {
    fn eq(&self, other: &Self) -> bool {
        self.as_slice() == other.as_slice()
    }
}
impl Eq for OwnedBinary {}
impl PartialEq<Binary<'_>> for OwnedBinary {
    fn eq(&self, other: &Binary) -> bool {
        self.as_slice() == other.as_slice()
    }
}

impl Drop for OwnedBinary {
    fn drop(&mut self) {
        unsafe { enif_release_binary(&mut self.0) };
    }
}

unsafe impl Send for OwnedBinary {}
unsafe impl Sync for OwnedBinary {}

impl FromIterator<u8> for OwnedBinary {
    fn from_iter<T: IntoIterator<Item = u8>>(iter: T) -> Self {
        let mut iter = iter.into_iter();
        let (lower, upper) = iter.size_hint();
        let size = upper.unwrap_or(lower);
        let mut bin = OwnedBinary::new(size);
        let mut i = 0;
        loop {
            match iter.next() {
                None => {
                    if bin.len() != i {
                        bin.realloc_or_copy(i);
                    }
                    return bin;
                }
                Some(x) => {
                    if bin.len() <= i {
                        bin.realloc_or_copy(i + i / 2 + 1);
                    }
                    bin.as_mut_slice()[i] = x;
                    i += 1;
                }
            }
        }
    }
}

impl<T: AsRef<[u8]>> From<T> for OwnedBinary {
    fn from(data: T) -> Self {
        Self::from_slice(data.as_ref())
    }
}

/// An immutable smart-pointer to an Erlang binary.
///
/// See [module-level doc](index.html) for more information.
#[derive(Copy, Clone)]
pub struct Binary<'a> {
    buf: *const u8,
    size: usize,
    term: Term<'a>,
}

impl<'a> Binary<'a> {
    /// Consumes `owned` and returns an immutable `Binary`.
    #[inline]
    pub fn from_owned(owned: OwnedBinary, env: Env<'a>) -> Self {
        // We are transferring ownership of `owned`'s data to the
        // environment. Therefore, we need to prevent `owned`'s destructor being
        // called at the end of this scope. The least error-prone solution (compared
        // to `mem::forget()`) is to wrap `owned` in a `ManuallyDrop` and EXPLICITLY
        // NOT CALL `ManuallyDrop::drop()`.
        let mut owned = std::mem::ManuallyDrop::new(owned);
        let term = unsafe { Term::new(env, enif_make_binary(env.as_c_arg(), &mut owned.0)) };
        Binary {
            buf: owned.0.data,
            size: owned.0.size,
            term,
        }
    }

    /// Copies `self`'s data into a new `OwnedBinary`.
    ///
    #[allow(clippy::wrong_self_convention)]
    #[inline]
    pub fn to_owned(&self) -> OwnedBinary {
        OwnedBinary::from_unowned(self)
    }

    /// Creates a `Binary` from `term`.
    ///
    /// # Errors
    ///
    /// If `term` is not a binary, an error will be returned.
    #[inline]
    pub fn from_term(term: Term<'a>) -> Result<Self, Error> {
        let mut binary = MaybeUninit::zeroed();
        if unsafe {
            enif_inspect_binary(
                term.get_env().as_c_arg(),
                term.as_c_arg(),
                binary.as_mut_ptr(),
            )
        } == 0
        {
            return Err(Error::BadArg);
        }

        let binary = unsafe { binary.assume_init() };
        Ok(Binary {
            buf: binary.data,
            size: binary.size,
            term,
        })
    }

    /// Creates a Binary from a `term` and the associated slice
    ///
    /// The `term` *must* be constructed from the given slice, it is not checked.
    pub(crate) unsafe fn from_term_and_slice(term: Term<'a>, binary: &[u8]) -> Self {
        Binary {
            term,
            buf: binary.as_ptr(),
            size: binary.len(),
        }
    }

    /// Creates a `Binary` from `term`.
    ///
    /// # Errors
    ///
    /// If `term` is not an `iolist`, an error will be returned.
    #[inline]
    pub fn from_iolist(term: Term<'a>) -> Result<Self, Error> {
        let env = term.get_env();
        let mut binary = MaybeUninit::zeroed();
        if unsafe {
            enif_inspect_iolist_as_binary(env.as_c_arg(), term.as_c_arg(), binary.as_mut_ptr())
        } == 0
        {
            return Err(Error::BadArg);
        }

        let mut binary = unsafe { binary.assume_init() };

        // Create a new binary term to own the data
        let term = unsafe { Term::new(env, enif_make_binary(env.as_c_arg(), &mut binary)) };

        Ok(Binary {
            buf: binary.data,
            size: binary.size,
            term,
        })
    }

    /// Returns an Erlang term representation of `self`.
    #[allow(clippy::wrong_self_convention)]
    #[inline]
    pub fn to_term<'b>(&self, env: Env<'b>) -> Term<'b> {
        self.term.in_env(env)
    }

    /// Extracts a slice containing the entire binary.
    #[inline]
    pub fn as_slice(&self) -> &'a [u8] {
        unsafe { ::std::slice::from_raw_parts(self.buf, self.size) }
    }

    /// Returns a new view into the same binary.
    ///
    /// This method is analogous to subslicing (e.g. `some_data[offset..length]`) in
    /// that it does not copy nor allocate data.
    ///
    /// # Errors
    ///
    /// If `offset + length` is out of bounds, an error will be returned.
    #[inline]
    pub fn make_subbinary(&self, offset: usize, length: usize) -> NifResult<Binary<'a>> {
        let min_len = length.checked_add(offset);
        if min_len.ok_or(Error::BadArg)? > self.size {
            return Err(Error::BadArg);
        }

        Ok(unsafe { self.make_subbinary_unchecked(offset, length) })
    }

    /// Returns a new view into the same binary.
    ///
    /// This method is an unsafe variant of `Binary::make_subbinary` in that it does not check for
    /// `offset + length < self.len()` and always returns a `Binary`.
    ///
    /// # Safety
    ///
    /// If `offset + length` is out of bounds, this call results in *undefined behavior*. The
    /// caller has to ensure that `offset + length < self.len()`.
    #[allow(unused_unsafe)]
    #[inline]
    pub unsafe fn make_subbinary_unchecked(&self, offset: usize, length: usize) -> Binary<'a> {
        let raw_term = unsafe {
            enif_make_sub_binary(
                self.term.get_env().as_c_arg(),
                self.term.as_c_arg(),
                offset,
                length,
            )
        };
        let term = unsafe { Term::new(self.term.get_env(), raw_term) };

        Binary {
            buf: unsafe { self.buf.add(offset) },
            size: length,
            term,
        }
    }
}

impl Borrow<[u8]> for Binary<'_> {
    fn borrow(&self) -> &[u8] {
        self.as_slice()
    }
}
impl Deref for Binary<'_> {
    type Target = [u8];
    fn deref(&self) -> &[u8] {
        self.as_slice()
    }
}
impl<'a> Decoder<'a> for Binary<'a> {
    fn decode(term: Term<'a>) -> Result<Self, Error> {
        Binary::from_term(term)
    }
}
impl Encoder for Binary<'_> {
    fn encode<'b>(&self, env: Env<'b>) -> Term<'b> {
        self.to_term(env)
    }
}
impl Hash for Binary<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.as_slice().hash(state);
    }
}
impl PartialEq for Binary<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.as_slice() == other.as_slice()
    }
}
impl Eq for Binary<'_> {}
impl PartialEq<OwnedBinary> for Binary<'_> {
    fn eq(&self, other: &OwnedBinary) -> bool {
        self.as_slice() == other.as_slice()
    }
}

/// ## Binary terms
impl<'a> Term<'a> {
    pub fn into_binary(self) -> NifResult<Binary<'a>> {
        Binary::from_term(self)
    }
}

impl<'a> From<Binary<'a>> for Term<'a> {
    #[inline]
    fn from(binary: Binary<'a>) -> Self {
        binary.term
    }
}

/// An newly-created, mutable Erlang binary.
///
/// See [module-level doc](index.html) for more information.
pub struct NewBinary<'a> {
    buf: *mut u8,
    size: usize,
    // safety: we must not expose `term` until it is no longer possible to get a
    // &mut ref to `buf`.
    term: Term<'a>,
}

impl<'a> NewBinary<'a> {
    /// Allocates a new zero-initialized `NewBinary`.
    #[inline]
    pub fn new(env: Env<'a>, size: usize) -> Self {
        let (buf, term) = unsafe { new_binary(env, size) };
        if size > 0 {
            // Safety: `new_binary` returned a non-null pointer to `size` writable bytes.
            unsafe { ptr::write_bytes(buf, 0, size) };
        }
        NewBinary { buf, term, size }
    }

    /// Allocates a new `NewBinary` for `data` and copies its contents.
    #[inline]
    pub fn from_slice(env: Env<'a>, data: &[u8]) -> Self {
        let (buf, term) = unsafe { new_binary(env, data.len()) };
        if !data.is_empty() {
            // Safety: `new_binary` returned a fresh buffer of `data.len()` writable bytes.
            unsafe { ptr::copy_nonoverlapping(data.as_ptr(), buf, data.len()) };
        }
        NewBinary {
            buf,
            term,
            size: data.len(),
        }
    }

    /// Extracts a slice containing the entire binary.
    #[inline]
    pub fn as_slice(&self) -> &[u8] {
        unsafe { ::std::slice::from_raw_parts(self.buf, self.size) }
    }

    /// Extracts a mutable slice of the entire binary.
    #[inline]
    pub fn as_mut_slice(&mut self) -> &mut [u8] {
        unsafe { ::std::slice::from_raw_parts_mut(self.buf, self.size) }
    }

    /// Create a `NewBinary` from an iterator.
    pub fn from_iter(env: Env<'a>, mut iter: impl ExactSizeIterator<Item = u8>) -> Self {
        let expected = iter.len();
        let (buf, term) = unsafe { new_binary(env, expected) };
        for written in 0..expected {
            match iter.next() {
                Some(byte) => {
                    // Safety: `written < expected`, and `buf` holds `expected` writable bytes.
                    unsafe { ptr::write(buf.add(written), byte) };
                }
                None => {
                    // Safety: `buf` is non-null (checked by `new_binary`) and the first `written`
                    // bytes were initialized in earlier iterations.
                    let initialized = unsafe { slice::from_raw_parts(buf, written) };
                    return Self::from_slice(env, initialized);
                }
            }
        }
        if let Some(extra) = iter.next() {
            // Safety: `buf` is non-null and all `expected` bytes were initialized above.
            let initialized = unsafe { slice::from_raw_parts(buf, expected) };
            let mut bytes = Vec::with_capacity(expected.saturating_add(1));
            bytes.extend_from_slice(initialized);
            bytes.push(extra);
            // Push element by element so an inaccurate remaining `size_hint` cannot trigger
            // a spurious capacity overflow after `ExactSizeIterator::len` already lied.
            for byte in iter {
                bytes.push(byte);
            }
            return Self::from_slice(env, &bytes);
        }
        NewBinary {
            buf,
            term,
            size: expected,
        }
    }
}

impl<'a> From<NewBinary<'a>> for Binary<'a> {
    #[inline]
    fn from(new_binary: NewBinary<'a>) -> Self {
        Binary::from_term(new_binary.term).unwrap()
    }
}

impl<'a> From<NewBinary<'a>> for Term<'a> {
    #[inline]
    fn from(new_binary: NewBinary<'a>) -> Self {
        new_binary.term
    }
}

impl Deref for NewBinary<'_> {
    type Target = [u8];
    #[inline]
    fn deref(&self) -> &[u8] {
        self.as_slice()
    }
}
impl DerefMut for NewBinary<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut [u8] {
        self.as_mut_slice()
    }
}
