use super::channel::ChannelSender;
use crate::codegen_runtime::NifReturned;
use crate::types::atom;
use crate::{Encoder, Env, OwnedEnv};
use std::future::{poll_fn, Future};
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::task::Poll;

/// Run the body of a `#[rustler::task]` and return its reference to the caller.
///
/// The task is cancelled when the calling process exits. If it panics, the caller receives
/// `{ref, {:error, :nif_panicked}}`.
#[doc(hidden)]
pub fn start_task<Request, F>(env: Env, sender: ChannelSender<Request>, future: F) -> NifReturned
where
    Request: Send + 'static,
    F: Future<Output = ()> + Send + 'static,
{
    let owner = env.pid();
    let panic_sender = sender.clone();

    let handle = super::spawn(async move {
        // Hold the payload until the message is sent, as dropping it may panic again.
        if let Err(_payload) = run_catching_panics(future).await {
            let _ = OwnedEnv::new().send_and_clear(&owner, |env| {
                (panic_sender, (atom::error(), atom::nif_panicked())).encode(env)
            });
        }
    });
    sender.cancel_on_exit(env, &owner, handle.abort_handle());

    NifReturned::Term(sender.encode(env).as_c_arg())
}

/// Await `future`, turning a panic in any of its polls into an error.
async fn run_catching_panics<F: Future>(future: F) -> std::thread::Result<F::Output> {
    let mut future = Box::pin(future);

    poll_fn(move |context| {
        // A future that panicked is not polled again, so its state cannot be observed.
        match catch_unwind(AssertUnwindSafe(|| future.as_mut().poll(context))) {
            Ok(Poll::Pending) => Poll::Pending,
            Ok(Poll::Ready(value)) => Poll::Ready(Ok(value)),
            Err(panic) => Poll::Ready(Err(panic)),
        }
    })
    .await
}
