/// `i`.
const IMAGINARY: (f64, f64) = (0.0, 1.0);

/// Complex trig function dispatch: returns (real, imag)
pub(crate) fn complex_trig(method: &str, a: f64, b: f64) -> (f64, f64) {
    match method {
        "sin" => (a.sin() * b.cosh(), a.cos() * b.sinh()),
        "cos" => (a.cos() * b.cosh(), -(a.sin() * b.sinh())),
        "tan" => complex_div(complex_trig("sin", a, b), complex_trig("cos", a, b)),
        "asin" => {
            // asin(z) = -i * ln(iz + sqrt(1 - z^2))
            let (re, im) = complex_asin(a, b);
            (re, im)
        }
        "acos" => {
            // acos(z) = pi/2 - asin(z)
            let (re, im) = complex_asin(a, b);
            (std::f64::consts::FRAC_PI_2 - re, -im)
        }
        "atan" => {
            // atan(z) = (ln(1-iz) - ln(1+iz)) * i / 2
            let (re, im) = complex_atan(a, b);
            (re, im)
        }
        "sec" => complex_recip(complex_trig("cos", a, b)),
        "cosec" => complex_recip(complex_trig("sin", a, b)),
        "cotan" => complex_div(complex_trig("cos", a, b), complex_trig("sin", a, b)),
        "asec" => complex_trig("acos", complex_recip((a, b)).0, complex_recip((a, b)).1),
        "acosec" => complex_trig("asin", complex_recip((a, b)).0, complex_recip((a, b)).1),
        "acotan" => complex_trig("atan", complex_recip((a, b)).0, complex_recip((a, b)).1),
        // `sinh(z) = -(sin(iz) * i)`, `cosh(z) = cos(iz)` and
        // `tanh(z) = -(tan(iz) * i)`, which decide the sign of a zero.
        "sinh" | "tanh" => {
            let circular = if method == "sinh" { "sin" } else { "tan" };
            let (ir, ii) = complex_mul(IMAGINARY, (a, b));
            let (re, im) = complex_mul(complex_trig(circular, ir, ii), IMAGINARY);
            // As prefix `-` does it: a zero real part stays positive.
            (0.0 - re, -im)
        }
        "cosh" => {
            let (ir, ii) = complex_mul(IMAGINARY, (a, b));
            complex_trig("cos", ir, ii)
        }
        "sech" => complex_recip(complex_trig("cosh", a, b)),
        "cosech" => complex_recip(complex_trig("sinh", a, b)),
        "cotanh" => complex_recip(complex_trig("tanh", a, b)),
        "asinh" => {
            // asinh(z) = ln(z + sqrt(z^2 + 1))
            let (z2r, z2i) = complex_mul((a, b), (a, b));
            let (sr, si) = complex_sqrt(z2r + 1.0, z2i);
            complex_ln(a + sr, b + si)
        }
        "acosh" => {
            // acosh(z) = ln(z + sqrt(z^2 - 1))
            let (z2r, z2i) = complex_mul((a, b), (a, b));
            let (sr, si) = complex_sqrt(z2r - 1.0, z2i);
            complex_ln(a + sr, b + si)
        }
        "atanh" => {
            // atanh(z) = 1/2 * ln((1+z)/(1-z))
            let num = (1.0 + a, b);
            let den = (1.0 - a, -b);
            let (qr, qi) = complex_div(num, den);
            let (lr, li) = complex_ln(qr, qi);
            (0.5 * lr, 0.5 * li)
        }
        "asech" => complex_trig("acosh", complex_recip((a, b)).0, complex_recip((a, b)).1),
        "acosech" => complex_trig("asinh", complex_recip((a, b)).0, complex_recip((a, b)).1),
        "acotanh" => complex_trig("atanh", complex_recip((a, b)).0, complex_recip((a, b)).1),
        // cis(z) = cos(z) + sin(z) * i
        "cis" => {
            let cos = complex_trig("cos", a, b);
            let sin = complex_mul(complex_trig("sin", a, b), IMAGINARY);
            (cos.0 + sin.0, cos.1 + sin.1)
        }
        _ => (f64::NAN, 0.0),
    }
}

fn complex_mul(a: (f64, f64), b: (f64, f64)) -> (f64, f64) {
    (a.0 * b.0 - a.1 * b.1, a.0 * b.1 + a.1 * b.0)
}

fn complex_div(a: (f64, f64), b: (f64, f64)) -> (f64, f64) {
    let denom = b.0 * b.0 + b.1 * b.1;
    if denom == 0.0 {
        return (f64::NAN, f64::NAN);
    }
    (
        (a.0 * b.0 + a.1 * b.1) / denom,
        (a.1 * b.0 - a.0 * b.1) / denom,
    )
}

fn complex_recip(z: (f64, f64)) -> (f64, f64) {
    complex_div((1.0, 0.0), z)
}

fn complex_sqrt(re: f64, im: f64) -> (f64, f64) {
    let r = (re * re + im * im).sqrt();
    let sr = ((r + re) / 2.0).sqrt();
    let si = ((r - re) / 2.0).sqrt();
    (sr, if im >= 0.0 { si } else { -si })
}

fn complex_ln(re: f64, im: f64) -> (f64, f64) {
    let r = (re * re + im * im).sqrt();
    (r.ln(), im.atan2(re))
}

// Cost: O(1).
fn complex_asin(a: f64, b: f64) -> (f64, f64) {
    // asin(z) = -i * ln(iz + sqrt(1 - z^2))
    let iz = complex_mul((a, b), IMAGINARY);
    let (z2r, z2i) = complex_mul((a, b), (a, b));
    let (sr, si) = complex_sqrt(1.0 - z2r, -z2i);
    complex_mul((0.0, -1.0), complex_ln(iz.0 + sr, iz.1 + si))
}

/// The two logarithms are taken apart: the logarithm of the quotient is on the
/// wrong side of the branch cut above `i` and below `-i`.
// Cost: O(1).
fn complex_atan(a: f64, b: f64) -> (f64, f64) {
    // The poles.
    if a == 0.0 && b.abs() == 1.0 {
        return (0.0, b * f64::INFINITY);
    }
    // atan(z) = (ln(1-iz) - ln(1+iz)) * i / 2
    let iz = complex_mul((a, b), IMAGINARY);
    let minus = complex_ln(1.0 - iz.0, -iz.1);
    let plus = complex_ln(1.0 + iz.0, iz.1);
    let (re, im) = complex_mul((minus.0 - plus.0, minus.1 - plus.1), IMAGINARY);
    (re / 2.0, im / 2.0)
}
