use rustler::{Env, Resource, ResourceArc, Term};

pub struct BenchResource;

#[rustler::resource_impl]
impl Resource for BenchResource {}

pub struct ManualResource;

impl Resource for ManualResource {}

pub fn load(env: Env) -> bool {
    env.register::<ManualResource>().is_ok()
}

#[rustler::nif]
pub fn noop_3(_a: Term, _b: Term, _c: Term) {}

#[rustler::nif]
pub fn make_resource() -> ResourceArc<BenchResource> {
    ResourceArc::new(BenchResource)
}

#[rustler::nif]
pub fn noop_resource(_r: &BenchResource) {}

#[rustler::nif]
pub fn make_manual_resource() -> ResourceArc<ManualResource> {
    ResourceArc::new(ManualResource)
}

#[rustler::nif]
pub fn noop_manual_resource(_r: &ManualResource) {}

mod raw {
    use rustler::sys::{self, c_char, c_int, ErlNifEnv, ErlNifTerm};

    macro_rules! raw_nif {
        ($name:literal, $arity:literal, $func:path) => {
            rustler::codegen_runtime::inventory::submit!(rustler::Nif {
                name: concat!($name, "\0").as_ptr() as *const c_char,
                arity: $arity,
                flags: 0,
                raw_func: $func,
            });
        };
    }

    unsafe extern "C" fn identity(
        _env: *mut ErlNifEnv,
        _argc: c_int,
        argv: *const ErlNifTerm,
    ) -> ErlNifTerm {
        *argv
    }
    raw_nif!("raw_identity", 1, identity);

    unsafe extern "C" fn empty_tuple(
        env: *mut ErlNifEnv,
        _argc: c_int,
        _argv: *const ErlNifTerm,
    ) -> ErlNifTerm {
        sys::enif_make_tuple_from_array(env, [].as_ptr(), 0)
    }
    raw_nif!("raw_empty_tuple", 0, empty_tuple);
}
