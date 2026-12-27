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
pub fn r#match<T1, T4, >(r#ref: f64, r#move: &T1, r#dyn: &mut f64, r#box: &mut crate::types::StructType, r#gen: Option<&mut T4>) -> ()
where
  T1: wrenfold_traits::Span2D<2, 1, ValueType = f64>,
  T4: wrenfold_traits::OutputSpan2D<2, 1, ValueType = f64>,
{
  // Operation counts:
  // add: 1
  // branch: 1
  // multiply: 2
  // total: 4
  
  let v004: f64 = r#move.get(1, 0);
  let v001: f64 = r#ref;
  let v000: f64 = r#move.get(0, 0);
  if let Some(r#gen) = r#gen {
    r#gen.set(0, 0, v000 * v001);
    r#gen.set(1, 0, v001 * v004);
  }
  *r#dyn = v000 + v001;
  *r#box = crate::types::StructType {
    x: v004,
    y: v001
  };
}

#[inline]
#[allow(non_snake_case, clippy::unused_unit, clippy::collapsible_else_if, clippy::needless_late_init, clippy::neg_multiply, unused_variables, unused_parens)]
pub fn integer_math<>(n: i64, x: f64) -> f64
{
  // Operation counts:
  // add: 3
  // call: 4
  // total: 7
  
  let v000: i64 = n;
  let v002: f64 = (v000) as f64;
  let v001: f64 = x;
  (v002).atan2(v001) + (v001).atan2((1i64) as f64) + ((2i64) as f64).ln() + (v002).sin()
}
