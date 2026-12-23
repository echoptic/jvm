//! Which calls compiled code replaces with the callee's code.
//!
//! The callee's frame is then missing on the native stack, but stack traces
//! still show it: see `stack::Scope`.
use crate::interp::Tier;
use crate::translate::Outline;
use crate::vm::*;

/// Longest code, in bytes, of a method that is worth it if it ever runs,
/// and of one that must be hot itself.
const SMALL: usize = 35;
const MEDIUM: usize = 100;
/// Methods this small do not make the caller any bigger.
const TINY: usize = 8;
/// Bytes that one method takes in altogether.
const TOTAL: usize = 600;
const MAX_DEPTH: usize = 6;

/// Should a call of `m` be replaced, at `depth` calls into a method that
/// has taken in `sofar` bytes?
pub fn is_worth(m: M, depth: usize, sofar: usize) -> bool {
    let j = &vm().jit;
    let f = m.flags;
    let len = m.code.len();
    // `native` alone: the VM has its own version of a Java method.
    let special = m.native.is_some() || f.is_native() || f.is_abstract() || m.poly != Poly::None;
    if !j.inlining || special || len == 0 || len > MEDIUM || f.is_synchronized() {
        return false;
    }
    if m.is_static() && m.klass.state != State::Initialized {
        return false;
    }
    if len > TINY {
        if depth > MAX_DEPTH || sofar + len > TOTAL {
            return false;
        }
        // Calls it got while others were counted: is this one ever made?
        let hot = m.tier == Tier::Compiled || m.heat >= j.call_limit;
        if !hot && (len > SMALL || m.heat < j.call_limit / 32) {
            return false;
        }
    }
    let code = &m.get().code;
    // Methods that only throw are not in the way of anything.
    if code[len - 1] == 0xbf && !Outline::of(m).branches {
        return false;
    }
    !crate::flow::has_subroutines(code)
}

/// Can no class override `m`?
pub fn is_final(m: M) -> bool {
    m.flags.is_final() || m.flags.is_private() || m.klass.flags.is_final() || m.poly != Poly::None
}
