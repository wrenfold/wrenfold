// wrenfold symbolic code generator.
// Copyright (c) 2024 Gareth Cross
// For license information refer to accompanying LICENSE file.
#include "wf/expressions/derivative_expression.h"

#include "wf/expressions/compound_expression_element.h"
#include "wf/expressions/function_expressions.h"
#include "wf/expressions/variable.h"

namespace wf {

void derivative::validate_argument(const scalar_expr& arg) {
  if (arg.is_type<variable, function_argument_variable, unique_variable,
                  compound_expression_element, symbolic_function_invocation>()) {
    return;
  }
  if (const auto* diff = get_if<const derivative>(arg);
      diff != nullptr && diff->differentiand().is_type<symbolic_function_invocation>()) {
    return;
  }
  throw type_error(
      "Cannot differentiate with respect to expression of type `{}` (value = {}). Expected a "
      "variable, a compound expression element, a symbolic function invocation, or its derivative.",
      arg.type_name(), arg);
}

scalar_expr derivative::create(scalar_expr function, scalar_expr arg, int order) {
  if (order <= 0) {
    throw invalid_argument_error("Order of the derivative must be >= 1");
  }

  validate_argument(arg);

  if (const derivative* d = get_if<const derivative>(function);
      d != nullptr && d->argument().is_identical_to(arg)) {
    // We are just increasing the order of a derivative taken with respect to the same variable.
    // dD(f(x), x, n)/dx = D(f(x), x, n + 1)
    return make_expr<derivative>(d->differentiand(), std::move(arg), d->order_ + order);
  }
  // dD(f(y), y, n)/dx = D(D(f(y), y, n), x, 1)
  return make_expr<derivative>(std::move(function), std::move(arg), order);
}

}  // namespace wf
