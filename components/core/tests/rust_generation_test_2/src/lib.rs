//! wrenfold symbolic code generator.
//! Copyright (c) 2024 Gareth Cross
#![allow(non_snake_case)]

#[cfg(test)]
mod generated;

#[test]
fn test_integer_powers() {
    use generated::{integer_power, seventeenth_power, wide_odd_power};

    assert_eq!(seventeenth_power(-2.0), -131072.0);
    assert_eq!(wide_odd_power(-2.0), f64::NEG_INFINITY);
    assert_eq!(integer_power(-2.0, -3), -0.125);
    assert_eq!(integer_power(f64::NAN, 0), 1.0);
    assert_eq!(integer_power(2.0, 1_i64 << 32), f64::INFINITY);
    assert_eq!(integer_power(2.0, -(1_i64 << 32)), 0.0);
    assert_eq!(integer_power(-1.0, i64::MAX), -1.0);
    assert_eq!(integer_power(-1.0, i64::MIN), 1.0);
    assert_eq!(integer_power(-0.0, i64::MIN + 1), f64::NEG_INFINITY);

    let base = 1.0 + 2.0_f64.powi(-32);
    let even = 1_i64 << 32;
    approx::assert_relative_eq!(
        integer_power(-base, even + 1),
        -base.powf(even as f64) * base,
        max_relative = 1e-14
    );
}

#[cfg(test)]
pub mod types {
    #[derive(Debug)]
    pub struct StructType {
        pub x: f64,
        pub y: f64,
    }

    /// Support methods so we can compare to the generated code.
    impl StructType {
        pub fn dot(&self, other: &StructType) -> f64 {
            self.x * other.x + self.y * other.y
        }

        pub fn lerp(&self, other: &StructType, alpha: f64) -> StructType {
            Self {
                x: other.x * alpha + self.x * (1.0 - alpha),
                y: other.y * alpha + self.y * (1.0 - alpha),
            }
        }
    }
}

#[test]
fn test_integer_math() {
    let n = -3_i64;
    let x = 0.75_f64;
    let expected = (n as f64).sin() + 2.0_f64.ln() + x.atan2(1.0) + (n as f64).atan2(x);
    approx::assert_abs_diff_eq!(generated::integer_math(n, x), expected, epsilon = 1.0e-14);
}

#[test]
fn test_keyword_arguments() {
    let input = nalgebra::Vector2::new(3.0, 5.0);
    let mut sum = 0.0;
    let mut point = types::StructType { x: 0.0, y: 0.0 };
    let mut scaled = nalgebra::Vector2::zeros();

    generated::r#match(2.0, &input, &mut sum, &mut point, Some(&mut scaled));
    assert_eq!(sum, 5.0);
    assert_eq!((point.x, point.y), (5.0, 2.0));
    assert_eq!(scaled, nalgebra::Vector2::new(6.0, 10.0));
}

#[cfg(test)]
pub mod external {
    use crate::types::StructType;

    /// An external function we call from generated code.
    pub fn interpolate_access(vec: &Vec<StructType>, x: f64) -> StructType {
        let x_floor = x.floor();
        let x_ceil = x.ceil();
        let alpha = x - x_floor;
        let i0 = x_floor as usize;
        let i1 = x_ceil as usize;
        vec.get(i0).unwrap().lerp(vec.get(i1).unwrap(), alpha)
    }
}

/// Test that we can call our external function that takes an opaque types (vector of custom structs).
#[test]
fn test_lookup_and_compute_inner_product() {
    use approx::assert_abs_diff_eq;

    const NUM_SAMPLES: usize = 20;
    let test_vector = (0..NUM_SAMPLES)
        .map(|i| (i as f64 + 0.5) / NUM_SAMPLES as f64)
        .map(|alpha| types::StructType {
            x: alpha.cos(),
            y: alpha.sin(),
        })
        .collect::<Vec<_>>();

    assert_abs_diff_eq!(
        external::interpolate_access(&test_vector, 0.0)
            .dot(&external::interpolate_access(&test_vector, 19.0)),
        generated::lookup_and_compute_inner_product(&test_vector, 0.0, 19.0),
        epsilon = 1.0e-15
    );
    assert_abs_diff_eq!(
        external::interpolate_access(&test_vector, 7.2)
            .dot(&external::interpolate_access(&test_vector, 0.23)),
        generated::lookup_and_compute_inner_product(&test_vector, 7.2, 0.23),
        epsilon = 1.0e-15
    );
    assert_abs_diff_eq!(
        external::interpolate_access(&test_vector, 16.0)
            .dot(&external::interpolate_access(&test_vector, 5.98)),
        generated::lookup_and_compute_inner_product(&test_vector, 16.0, 5.98),
        epsilon = 1.0e-15
    );
}
