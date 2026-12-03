//! Machine generated code.
#![cfg_attr(rustfmt, rustfmt_skip)]

#[inline]
#[allow(non_snake_case, clippy::unused_unit, clippy::collapsible_else_if, clippy::needless_late_init, clippy::neg_multiply, unused_variables, unused_parens)]
pub fn lookup_and_compute_inner_product<>(vec: &std::vec::Vec<crate::types::StructType>, a: f64, b: f64) -> f64
{
  // Operation counts:
  // add: 1
  // call: 2
  // multiply: 2
  // total: 5
  
  let v004: f64 = b;
  let v001: f64 = a;
  let v005: crate::types::StructType = crate::external::interpolate_access(vec, v004);
  let v002: crate::types::StructType = crate::external::interpolate_access(vec, v001);
  v002.x * v005.x + v002.y * v005.y
}

#[inline]
#[allow(non_snake_case, clippy::unused_unit, clippy::collapsible_else_if, clippy::needless_late_init, clippy::neg_multiply, unused_variables, unused_parens)]
pub fn integer_power<>(base: f64, exponent: i64) -> f64
{
  // Operation counts:
  // call: 1
  // total: 1
  
  let v01: i64 = exponent;
  let v00: f64 = base;
  (match (v00, v01) {
    (x, n) if i64::from(n as i32) == n => x.powi(n as i32),
    (x, n) => {
      // Split off the low 10 bits so the even part is exactly representable as f64.
      let low = n % 1024;
      x.abs().powf((n - low) as f64) * x.powi(low as i32)
    }
  })
}

#[inline]
#[allow(non_snake_case, clippy::unused_unit, clippy::collapsible_else_if, clippy::needless_late_init, clippy::neg_multiply, unused_variables, unused_parens)]
pub fn seventeenth_power<>(base: f64) -> f64
{
  // Operation counts:
  // call: 1
  // total: 1
  
  let v00: f64 = base;
  (v00).powi((17i64) as i32)
}

#[inline]
#[allow(non_snake_case, clippy::unused_unit, clippy::collapsible_else_if, clippy::needless_late_init, clippy::neg_multiply, unused_variables, unused_parens)]
pub fn wide_odd_power<>(base: f64) -> f64
{
  // Operation counts:
  // call: 1
  // total: 1
  
  let v00: f64 = base;
  (match (v00, 9007199254740993i64) {
    (x, n) if i64::from(n as i32) == n => x.powi(n as i32),
    (x, n) => {
      // Split off the low 10 bits so the even part is exactly representable as f64.
      let low = n % 1024;
      x.abs().powf((n - low) as f64) * x.powi(low as i32)
    }
  })
}
