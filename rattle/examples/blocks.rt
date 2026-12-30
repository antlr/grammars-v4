// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! An `async` block has an `async fn`'s clauses, which name what it captures.

use core::future::Future;
use core::task::{Context, Poll, Waker};

fn run<F: Future + Drop>(mut future: F) -> F::Output
    requires { F-Future.reaches future future Poll.Pending }
    ensures { (last : F) × F-Future.reaches future last (Poll.Ready result) }
{
    let mut context = Context::from_waker(Waker::noop());
    loop {
        if let Poll::Ready(output) = F::poll(&pin mut future, &mut context) {
            return output;
        }
    }
}

async fn nothing() {}

fn main() -> u8
    ensures { result ≡ 42 }
{
    let half = 21u8;
    run(async move
        requires { half + half < 2 ^ 8 }
        ensures { result ≡ half + half }
    {
        nothing().await;
        half + half
    })
}
