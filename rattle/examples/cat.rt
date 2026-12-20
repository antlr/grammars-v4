// Copyright 2026 Anthropic PBC
// SPDX-License-Identifier: Apache-2.0

//! Copies its input to its output. The input may never end.

#![never_panics]

use std::io::{self, Errno};

const INPUT: u32 = 0;
const OUTPUT: u32 = 1;

/// A write may take only some of the bytes.
fn write_all(mut bytes: &[u8]) -> Result<(), Errno>
    requires io { specs.Behind io.old bytes.now × (length bytes.now ≤ 4096) }
    always io { specs.Own specs.Copying io.log }
    ensures io { elim result [ Ok _ ↦ specs.Behind io.new [] | Err _ ↦ specs.HasFailed io.new ] }
{
    while bytes.len() > 0 {
        let written = io::write(OUTPUT, bytes)?;
        bytes = bytes.split_at(written).1;
    }
    Ok(())
}

fn copy() -> Result<(), Errno>
    requires io { specs.Behind io.old [] }
    always io { specs.Own specs.Copying io.log }
    ensures io { elim result [ Ok _ ↦ specs.IsDone io.new | Err _ ↦ specs.HasFailed io.new ] }
{
    let mut buffer = [0; 4096];
    loop {
        let count = io::read(INPUT, &mut buffer)?;
        if count == 0 {
            return Ok(());
        }
        write_all(buffer.split_at(count).0)?;
    }
}

#[never_panics]
fn main() -> u8
    always io { specs.Own specs.Copying io.log }
    ensures io { specs.Exits result (specs.all_calls io.log) }
{
    match copy() {
        Ok(()) => 0,
        Err(_) => 1,
    }
}
