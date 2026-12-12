/* @(#)e_log.c 1.3 95/01/18 */
/*
 * ====================================================
 * Copyright (C) 1993 by Sun Microsystems, Inc. All rights reserved.
 *
 * Developed at SunSoft, a Sun Microsystems, Inc. business.
 * Permission to use, copy, modify, and distribute this
 * software is freely granted, provided that this notice 
 * is preserved.
 * ====================================================
 */
// Adapted from https://www.netlib.org/fdlibm/e_log.c for integer line
// lengths. A one-ulp difference (e.g. log(3) on macOS) changes DP ties.
// Restrict to positive integers so x >= 2 and the exponent never vanishes.
pub(super) fn line_weight(length: usize) -> f64 {
    if length == 0 {
        return 0.1;
    }
    let bits = ((length + 1) as f64).to_bits();
    let fraction = bits & ((1u64 << 52) - 1);
    let top = fraction >> 32;
    let adjust = u64::from(top + 0x95f64 >= 0x100000);
    let k = ((bits >> 52) - 1023 + adjust) as f64;
    let f = f64::from_bits(fraction | ((1023 - adjust) << 52)) - 1.0;
    let hi = k * f64::from_bits(0x3fe62e42fee00000);
    let lo = k * f64::from_bits(0x3dea39ef35793c76);
    let correction = if (top + 2) & 0xfffff < 3 {
        f * f * (0.5 - (1.0 / 3.0) * f) - lo
    } else {
        let s = f / (2.0 + f);
        let z = s * s;
        let w = z * z;
        let [a, b, c, d, e, g, h] = [
            0x3fe5555555555593, 0x3fd999999997fa04, 0x3fd2492494229359,
            0x3fcc71c51d8e78af, 0x3fc7466496cb03de, 0x3fc39a09d078c69f,
            0x3fc2f112df3e5244,
        ].map(f64::from_bits);
        let odd = z * w.mul_add(w.mul_add(w.mul_add(h, e), c), a);
        let even = w * w.mul_add(w.mul_add(g,d), b);
        let r = even + odd;
        if (0x6147a..=0x6b851).contains(&top) {
            let q = 0.5 * f * f;
            q - s.mul_add(q + r, lo)
        } else {
            s.mul_add(f - r, -lo)
        }
    };
    1.0 + (hi - (correction - f))
}
