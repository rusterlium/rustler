mod nif_call_overhead;
mod nif_record;
mod nif_struct;
mod nif_various;

rustler::init!("Elixir.Benchmark", load = load);

fn load(env: rustler::Env, _: rustler::Term) -> bool {
    nif_call_overhead::load(env)
}
