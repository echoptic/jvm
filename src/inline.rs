//! Which methods compiled code may contain instead of calling them.
//!
//! Only straight-line code that cannot throw qualifies: getters, setters,
//! constants, simple arithmetic, empty constructors, and methods that just
//! call another such method. As nothing in it can fail or run other code,
//! no stack trace can ever show that its frame is missing.
use crate::classfile::tag;
use crate::jit::arg_types;
use crate::rt::special_target;
use crate::translate::{instr_len, u16_at};
use crate::types::*;
use crate::vm::*;

/// Longest body, in bytes.
const MAX_CODE: usize = 32;
const MAX_DEPTH: usize = 4;

/// Does `m` qualify, given whether its first argument is known not to be
/// null? (For an instance method it is.)
pub fn is_leaf(m: M, first: bool) -> bool {
    vm().jit.inlining && check(m, first, 0).is_some()
}

/// None if `m` does not qualify. The analysis tracks for each value just
/// whether it is the first argument, and that not null.
fn check(m: M, first: bool, depth: usize) -> Option<()> {
    let code = &m.get().code;
    let f = m.flags;
    if code.is_empty() || code.len() > MAX_CODE || depth > MAX_DEPTH || f.is_synchronized() || f.is_native() || f.is_abstract() || m.poly != Poly::None {
        return None;
    }
    if m.is_static() && m.klass.state != State::Initialized {
        return None;
    }
    let k = m.klass;
    let mut locals = vec![false; m.max_locals as usize + 1];
    locals[0] = first;
    let mut stack: Vec<bool> = vec![];
    let mut pc = 0;
    loop {
        let op = code[pc];
        let drop = |s: &mut Vec<bool>, n: usize| -> Option<()> { s.len().checked_sub(n).map(|l| s.truncate(l)) };
        match op {
            0x00 | 0x84 => {}
            0x01..=0x11 => stack.push(false),
            0x12..=0x14 => {
                let i = if op == 0x12 { code[pc + 1] as u16 } else { u16_at(code, pc + 1) };
                if !matches!(k.cp.tag(i), tag::INTEGER | tag::FLOAT | tag::LONG | tag::DOUBLE | tag::OBJECT_R) {
                    return None;
                }
                stack.push(false);
            }
            0x15..=0x19 => stack.push(locals[code[pc + 1] as usize]),
            0x1a..=0x2d => stack.push(locals[(op as usize - 0x1a) % 4]),
            0x36..=0x3a => locals[code[pc + 1] as usize] = stack.pop()?,
            0x3b..=0x4e => locals[(op as usize - 0x3b) % 4] = stack.pop()?,
            // Arithmetic; integer division can throw.
            0x60..=0x6b | 0x6e | 0x6f | 0x78..=0x83 => {
                drop(&mut stack, 2)?;
                stack.push(false);
            }
            0x74..=0x77 | 0x85..=0x93 => {
                drop(&mut stack, 1)?;
                stack.push(false);
            }
            0xac..=0xb1 => return Some(()),
            0xb2..=0xb5 => {
                let f = peek_field(k, u16_at(code, pc + 1))?;
                if f.is_static() != (op <= 0xb3) || (f.is_static() && f.klass.state != State::Initialized) {
                    return None;
                }
                if op & 1 == 1 {
                    stack.pop()?;
                }
                if op >= 0xb4 && !stack.pop()? {
                    return None;
                }
                if op & 1 == 0 {
                    stack.push(false);
                }
            }
            0xb6..=0xb8 => {
                let mut c = peek_method(k, u16_at(code, pc + 1))?;
                if c.is_static() != (op == 0xb8) {
                    return None;
                }
                let args = arg_types(c).len();
                let this = stack.len().checked_sub(args)?;
                let first = args > 0 && stack[this];
                if op != 0xb8 && !first {
                    return None;
                }
                match op {
                    0xb6 if !is_final(c) => return None,
                    0xb7 => c = special_target(k, c),
                    _ => {}
                }
                check(c, first, depth + 1)?;
                stack.truncate(this);
                if c.ret != Kind::Void {
                    stack.push(false);
                }
            }
            _ => return None,
        }
        pc += instr_len(code, pc);
    }
}

/// Can no class override `m`?
pub fn is_final(m: M) -> bool {
    m.flags.is_final() || m.flags.is_private() || m.klass.flags.is_final() || m.poly != Poly::None
}
