//! sun.security.ec natives: elliptic curve keys, ECDH and ECDSA, by the
//! RustCrypto crates. The JDK has Java code for making keys, ECDH and signing
//! on the P curves, but checks every signature, so every certificate, here.
//!
//! Curves come as the DER encoding of their name's object identifier. The
//! results are those of HotSpot's library, to the byte for the same random
//! seed (on secp256k1 the crate picks the smaller of the two valid values of
//! s), except that a zero private key or a seed too short for the curve,
//! which the JDK never passes, is an error.
use crate::natives::Entry;
use crate::types::*;
use crate::vm::*;
use ecdsa::elliptic_curve::bigint::{NonZero, One, Unsigned};
use ecdsa::elliptic_curve::sec1::{FromSec1Point, ModulusSize, ToSec1Point};
use ecdsa::elliptic_curve::{AffinePoint, Curve, CurveArithmetic, FieldBytes, FieldBytesSize, NonZeroScalar, PublicKey, ecdh};
use ecdsa::{EcdsaCurve, Signature, hazmat};

pub const ENTRIES: &[Entry] = &[
    ("sun/security/ec/ECKeyPairGenerator.isCurveSupported([B)Z", |_, a| Ok(curve(a.r(0).data()).is_some().v())),
    ("sun/security/ec/ECKeyPairGenerator.generateECKeyPair(I[B[B)[Ljava/lang/Object;", |_, a| {
        let (private, public) = known(a.r(1))?.generate(a.r(2).data()).ok_or_else(key_error)?;
        let r = new_array(boot_class(b"[Ljava/lang/Object;")?, 2)?;
        r.set_elem(0, new_byte_array(&private)?);
        r.set_elem(1, new_byte_array(&public)?);
        Ok(r.v())
    }),
    ("sun/security/ec/ECDHKeyAgreement.deriveKey([B[B[B)[B", |_, a| {
        let secret = known(a.r(2))?.derive(a.r(0).data(), a.r(1).data());
        Ok(new_byte_array(&secret.ok_or_else(|| throw_new("java/lang/IllegalStateException"))?)?.v())
    }),
    // The last argument is a random number to hide the time signing takes:
    // these crates always take the same time.
    ("sun/security/ec/ECDSASignature.signDigest([B[B[B[BI)[B", |_, a| {
        let signature = known(a.r(2))?.sign(a.r(0).data(), a.r(1).data(), a.r(3).data());
        Ok(new_byte_array(&signature.ok_or_else(key_error)?)?.v())
    }),
    ("sun/security/ec/ECDSASignature.verifySignedDigest([B[B[B[B)Z", |_, a| {
        Ok(known(a.r(3))?.verify(a.r(0).data(), a.r(1).data(), a.r(2).data()).is_some().v())
    }),
];

fn key_error() -> Throw {
    throw_new("java/security/KeyException")
}
fn known(params: Ref) -> R<&'static dyn Natives> {
    curve(params.data()).ok_or_else(|| throw_new("java/security/InvalidAlgorithmParameterException"))
}
fn curve(params: &[u8]) -> Option<&'static dyn Natives> {
    Some(match params {
        b"\x06\x08\x2a\x86\x48\xce\x3d\x03\x01\x07" => &p256::NistP256,
        b"\x06\x05\x2b\x81\x04\x00\x22" => &p384::NistP384,
        b"\x06\x05\x2b\x81\x04\x00\x23" => &p521::NistP521,
        b"\x06\x05\x2b\x81\x04\x00\x0a" => &k256::Secp256k1,
        _ => return None,
    })
}

/// None is an argument that isn't valid, or a wrong signature.
trait Natives {
    fn generate(&self, seed: &[u8]) -> Option<(Vec<u8>, Vec<u8>)>;
    fn derive(&self, private: &[u8], public: &[u8]) -> Option<Vec<u8>>;
    fn sign(&self, digest: &[u8], private: &[u8], seed: &[u8]) -> Option<Vec<u8>>;
    fn verify(&self, signature: &[u8], digest: &[u8], public: &[u8]) -> Option<()>;
}

impl<C: EcdsaCurve + CurveArithmetic> Natives for C
where
    FieldBytesSize<C>: ModulusSize,
    AffinePoint<C>: FromSec1Point<C> + ToSec1Point<C>,
{
    fn generate(&self, seed: &[u8]) -> Option<(Vec<u8>, Vec<u8>)> {
        let key = random_scalar::<C>(seed)?;
        let public = PublicKey::from_secret_scalar(&key).to_sec1_point(false);
        Some((FieldBytes::<C>::from(key).to_vec(), public.as_bytes().to_vec()))
    }
    fn derive(&self, private: &[u8], public: &[u8]) -> Option<Vec<u8>> {
        let secret = ecdh::diffie_hellman(private_key::<C>(private)?, public_key::<C>(public)?.as_affine());
        Some(secret.raw_secret_bytes().to_vec())
    }
    fn sign(&self, digest: &[u8], private: &[u8], seed: &[u8]) -> Option<Vec<u8>> {
        if digest.is_empty() {
            return None;
        }
        let (signature, _) = hazmat::sign_prehashed(&private_key::<C>(private)?, &random_scalar(seed)?, digest).ok()?;
        Some(signature.to_bytes().to_vec())
    }
    fn verify(&self, signature: &[u8], digest: &[u8], public: &[u8]) -> Option<()> {
        // r and s, of the same length, but without zeros that both start with.
        let half = signature.len() / 2;
        let mut parts = [FieldBytes::<C>::default(), FieldBytes::<C>::default()];
        let zeros = parts[0].len().checked_sub(half)?;
        if half == 0 || signature.len() % 2 != 0 {
            return None;
        }
        for (part, bytes) in parts.iter_mut().zip(signature.chunks(half)) {
            part[zeros..].copy_from_slice(bytes);
        }
        let [r, s] = parts;
        // Of the two valid values of s, the crate takes only the smaller one on secp256k1.
        let signature = Signature::<C>::from_scalars(r, s).ok()?.normalize_s();
        hazmat::verify_prehashed(&public_key::<C>(public)?.to_projective(), digest, &signature).ok()
    }
}

/// `bytes`, big-endian, modulo m, in a time that depends only on their number.
fn modulo<U: Unsigned>(bytes: &[u8], m: &NonZero<U>) -> U {
    let mut r = U::zero();
    for &b in bytes {
        for _ in 0..8 {
            r = r.add_mod(&r, m);
        }
        r = r.add_mod(&U::from(b), m);
    }
    r
}

/// From 1 to the curve's order - 1. The seed is twice as long as the order,
/// which makes all of them equally likely.
fn random_scalar<C: Curve + CurveArithmetic>(seed: &[u8]) -> Option<NonZeroScalar<C>> {
    let seed = seed.get(..2 * FieldBytes::<C>::default().len())?;
    let max = NonZero::new(*C::ORDER.as_ref() - C::Uint::one()).into_option()?;
    NonZeroScalar::from_uint(modulo(seed, &max) + C::Uint::one()).into_option()
}
fn private_key<C: Curve + CurveArithmetic>(bytes: &[u8]) -> Option<NonZeroScalar<C>> {
    NonZeroScalar::from_uint(modulo(bytes, C::ORDER.as_nz_ref())).into_option()
}
/// Only a whole point is a key, no compressed one. It must be on the curve.
fn public_key<C: CurveArithmetic>(bytes: &[u8]) -> Option<PublicKey<C>>
where
    FieldBytesSize<C>: ModulusSize,
    AffinePoint<C>: FromSec1Point<C> + ToSec1Point<C>,
{
    if bytes.first() == Some(&4) { PublicKey::from_sec1_bytes(bytes).ok() } else { None }
}
