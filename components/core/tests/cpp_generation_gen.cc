// wrenfold symbolic code generator.
// Copyright (c) 2024 Gareth Cross
// For license information refer to accompanying LICENSE file.
#include <fstream>
#include <ranges>

#include "wf/code_generation/cpp_code_generator.h"
#include "wf/code_generation/declare_external_function.h"

#include "test_expressions_codegen.h"

namespace wf {

struct temporary_name_external
    : declare_external_function<temporary_name_external, scalar_expr, type_list<scalar_expr>> {
  static constexpr std::string_view name() noexcept { return "v01_1"; }
  static constexpr auto arg_names() noexcept { return std::make_tuple("x"); }
};

class custom_cpp_code_generator final : public cpp_code_generator {
 public:
  using cpp_code_generator::cpp_code_generator;
  using cpp_code_generator::operator();

  std::string operator()(const ast::call_external_function& func) const override {
    return fmt::format("test::{}({})", func.function.name(),
                       fmt::join(func.args | std::views::transform(*this), ", "));
  }

  std::string operator()(const custom_type& custom) const override {
    if (custom.is_native_type<symbolic::Point2d>()) {
      return "wf::numeric::Point2d";
    }
    if (custom.is_native_type<symbolic::Circle>()) {
      return "wf::numeric::Circle";
    }
    if (custom.is_native_type<symbolic::MixedNumerics>()) {
      return "wf::numeric::MixedNumerics";
    }
    if (custom.is_native_type<symbolic::FancyAggregateType>()) {
      return "wf::numeric::FancyAggregateType";
    }
    return cpp_code_generator::operator()(custom);
  }

  std::string operator()(const matrix_type& mat) const override {
    if (matrix_type_behavior() == cpp_matrix_type_behavior::eigen) {
      return cpp_code_generator::operator()(mat);
    }
    return fmt::format("Eigen::Matrix<Scalar, {}, {}>", mat.rows(), mat.cols());
  }

  std::string operator()(const ast::construct_matrix& construct) const override {
    if (matrix_type_behavior() == cpp_matrix_type_behavior::eigen) {
      return cpp_code_generator::operator()(construct);
    }
    return fmt::format("(Eigen::Matrix<Scalar, {}, {}>() << {}).finished()", construct.type.rows(),
                       construct.type.cols(),
                       fmt::join(construct.args | std::views::transform(*this), ", "));
  }
};

}  // namespace wf

int main() {
  using namespace wf;
  // This generator is built twice:
#ifndef USE_EIGEN
  const custom_cpp_code_generator generator{cpp_matrix_type_behavior::generic_span};
#else
  const custom_cpp_code_generator generator{cpp_matrix_type_behavior::eigen};
#endif
  std::string functions = generate_test_expressions(generator);
  generate_func(
      generator, functions,
      [](ta::int_scalar_expr i, scalar_expr f) {
        return ta::static_matrix<6, 1>{iverson(i == f), iverson(i < f), iverson(i <= f),
                                       iverson(f == i), iverson(f < i), iverson(f <= i)};
      },
      "mixed_comparisons", arg("i"), arg("f"));
  generate_func(
      generator, functions, [](scalar_expr a, scalar_expr b) { return a + b; },
      "temporary_name_collision", arg("v01"), arg("x"));
  generate_func(
      generator, functions,
      [](scalar_expr a, scalar_expr b, scalar_expr c, scalar_expr d) { return a + b + c + d; },
      "temporary_name_collision_suffixed", arg("v01"), arg("v01_1"), arg("v01_2"), arg("x"));
  generate_func(
      generator, functions, [](scalar_expr a, scalar_expr b) { return where(a > b, a - b, b - a); },
      "temporary_name_collision_conditional", arg("v000"), arg("v009"));
  generate_func(
      generator, functions,
      [](scalar_expr x) { return where(x > 0, x + scalar_expr{"v001_1"}, x); },
      "temporary_name_collision_free_symbol", arg("v001"));
  generate_func(
      generator, functions,
      [](scalar_expr x, scalar_expr y) {
        return std::make_tuple(
            return_value(x + y), output_arg("v000", ta::static_matrix<1, 1>{make_vector(x - y)}),
            optional_output_arg("v001", ta::static_matrix<1, 1>{make_vector(x * y)}));
      },
      "temporary_name_collision_outputs", arg("x"), arg("y"));
  // Use unqualified calls so a temporary cannot hide the external function.
  const cpp_code_generator external_generator{cpp_matrix_type_behavior::generic_span};
  generate_func(
      external_generator, functions,
      [](scalar_expr x, scalar_expr y) { return temporary_name_external::call(x + y) + x + y; },
      "temporary_name_collision_external", arg("v01"), arg("y"));
  generate_func(
      external_generator, functions,
      [](scalar_expr x, scalar_expr y) {
        return where(x > y, temporary_name_external::call(x), y);
      },
      "temporary_name_collision_external_conditional", arg("v01"), arg("y"));
  generate_func(
      generator, functions,
      [](symbolic::Point2d p) {
        return std::make_tuple(return_value(p), output_arg("out", p),
                               optional_output_arg("optional", p));
      },
      "forward_custom_type", arg("p"));
  generate_func(
      generator, functions,
      [](symbolic::FancyAggregateType p) {
        return std::make_tuple(return_value(p), output_arg("out", p),
                               optional_output_arg("optional", p));
      },
      "forward_nested_custom_type", arg("p"));
  generate_func(
      generator, functions, [](scalar_expr x, ta::int_scalar_expr n) { return pow(x, n); },
      "integer_power", arg("x"), arg("n"));
  generate_func(
      generator, functions, [](scalar_expr x) { return pow(x, 9007199254740993LL); },
      "wide_odd_power", arg("x"));
  generate_func(
      generator, functions, [](scalar_expr x) { return 7 * signum(x); }, "scaled_signum", arg("x"));
  generate_func(
      generator, functions, [](scalar_expr x) { return -signum(x); }, "negated_signum", arg("x"));
  const std::string code = generator.apply_preamble(functions, "gen");

  std::ofstream output{GENERATOR_OUTPUT_FILE, std::ios::binary | std::ios::out};
  output.write(code.data(), code.size());
  output.flush();
  WF_ASSERT(output.good());
  return 0;
}
