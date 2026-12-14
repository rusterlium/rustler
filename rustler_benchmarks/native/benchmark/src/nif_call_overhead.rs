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
