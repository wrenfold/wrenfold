"""
Test the code-generation wrapper.

Most of the output code generation is tested by cpp_generation_test/rust_generation_test. The
examples are also run as tests - these offer a lot more diverse coverage. The purpose of this
test is just to validate that the wrapper works and exposes the correct members.
"""

from __future__ import annotations

import dataclasses
import typing
import unittest

import numpy as np
import wrenfold as wf
from wrenfold import ast, exceptions, external_functions, sym, type_info
from wrenfold.code_generation import Argument, ArgumentDirection, OutputKey

from .test_base import MathTestBase


def func1(x: wf.FloatScalar, y: wf.FloatScalar, v: wf.Vector2):
    """A test function."""
    return (v.T * v)[0] * x + 5 * x * sym.pow(y, 3.1)


def func2(x: wf.Vector2, y: wf.Vector2, z: wf.FloatScalar):
    """Another test function with some output args."""
    m = sym.where(
        z > x[1],
        (x * y.transpose() + sym.eye(2) * sym.cos(z / x[0])).squared_norm(),
        z * 5,
    )
    diff_x = sym.vector(m).jacobian(x)
    diff_y = sym.vector(m).jacobian(y)
    diff_z = sym.vector(m).jacobian([z])
    return [
        wf.ReturnValue(m),
        wf.OutputArg(diff_x, name="diff_x", is_optional=False),
        wf.OutputArg(diff_y, name="diff_y", is_optional=False),
        wf.OutputArg(diff_z, name="diff_z", is_optional=True),
    ]


@dataclasses.dataclass
class Point2d:
    """A custom type."""

    x: wf.FloatScalar
    y: wf.FloatScalar


def rotate_point(angle: wf.FloatScalar, p: Point2d):
    R = sym.matrix([[sym.cos(angle), -sym.sin(angle)], [sym.sin(angle), sym.cos(angle)]])
    p_rotated = R * sym.vector(p.x, p.y)
    p_out = Point2d(*p_rotated)
    return [wf.OutputArg(p_out, name="p_rotated")]


class OpaqueType(wf.Opaque):
    """An external type we will pass to our test external function."""


external_func = external_functions.declare_external_function(
    "external_func",
    arguments=[("foo", OpaqueType), ("bar", wf.FloatScalar)],
    return_type=wf.FloatScalar,
)


def opaque_type_func(u: OpaqueType, x: wf.FloatScalar, y: wf.FloatScalar):
    """Use an opaque type as an argument to a generated function."""
    f = external_func(u, x * y + 3)
    return f + sym.cos(x * y)


@dataclasses.dataclass
class NestedType1:
    x: wf.FloatScalar
    y: wf.FloatScalar


@dataclasses.dataclass
class NestedType2:
    v: wf.Vector2
    z: wf.FloatScalar


@dataclasses.dataclass
class NestedType3:
    """A custom type that uses two other custom types."""

    fizz: NestedType1
    buzz: NestedType2


def nested_type_func(arg0: NestedType1, arg1: NestedType3):
    """Ingest custom types and do something with them."""
    return (
        sym.cos(arg0.x * arg0.y) / sym.pow(arg1.fizz.x, arg1.buzz.v.norm())
        + arg1.fizz.y * arg1.buzz.z
    )


class CustomCppGenerator(wf.CppGenerator):
    """Customize C++ generation."""

    def format_call_std_function(self, element: ast.CallStdFunction) -> str:
        if element.function == wf.StdMathFunction.Cos:
            return f"custom::cos({self.format(element.args[0])})"
        return self.super_format(element)

    def format_call_external_function(self, element: ast.CallExternalFunction) -> str:
        if external_func == element.function:
            args = ", ".join(self.format(x) for x in element.args)
            return f"custom::{element.function.name}({args})"
        return self.super_format(element)


BooleanAnnotation = typing.Annotated[sym.Expr, type_info.NumericType.Bool]
InvalidScalarAnnotation = typing.Annotated[sym.Expr, "No numeric type specified"]
InvalidMatrixAnnotation1 = typing.Annotated[sym.MatrixExpr, "No shape specified"]
InvalidMatrixAnnotation2 = typing.Annotated[
    sym.MatrixExpr, wf.Shape(2, 1), wf.Shape(5, 6), "Two shapes specified"
]


@dataclasses.dataclass
class InvalidType1:
    """Invalid because we annotated with sym.Expr directly."""

    foo: sym.Expr


@dataclasses.dataclass
class InvalidType2:
    """Invalid because we annotated with sym.MatrixExpr directly."""

    foo: sym.MatrixExpr


class InvalidType3:
    """Invalid because it is not a dataclass."""

    foo: wf.FloatScalar
    bar: wf.Matrix3


class CodeGenerationWrapperTest(MathTestBase):
    def test_rust_forbidden_raw_identifiers(self):
        scalar = type_info.ScalarType(type_info.NumericType.Float)
        for name in ("_", "crate", "self", "Self", "super"):
            with self.subTest(name=name):
                desc = wf.FunctionDescription("identity")
                desc.set_return_value(desc.add_input_argument(name, scalar))
                with self.assertRaisesRegex(exceptions.InvalidArgumentError, f"`{name}`"):
                    wf.RustGenerator().generate(wf.transpile(desc))

    def test_cpp_minimum_integer(self):
        def below_minimum(n: wf.IntScalar):
            return sym.iverson(n < -(2**63))

        # The magnitude of INT64_MIN cannot be written as a signed decimal literal.
        code = wf.generate_function(below_minimum, generator=wf.CppGenerator())
        self.assertNotIn("9223372036854775808", code)
        self.assertIn("INT64_MIN", code)

    def test_cpp_helper_name_collisions(self):
        scalar = type_info.ScalarType(type_info.NumericType.Float)
        for name in ("_x", "Scalar", "T0"):
            for direction in ("input", "output", "optional_output"):
                with self.subTest(name=name, direction=direction):
                    desc = wf.FunctionDescription("collision")
                    x = desc.add_input_argument("x", type_info.MatrixType(2, 1))
                    if direction == "input":
                        y = desc.add_input_argument(name, scalar)
                        desc.set_return_value(x[0] + y)
                    else:
                        desc.add_output_argument(name, direction == "optional_output", x[0])
                    definition = wf.transpile(desc)
                    generator = wf.CppGenerator()
                    for generate, element in (
                        (generator.generate, definition),
                        (generator.format, definition.signature),
                    ):
                        with self.assertRaisesRegex(exceptions.InvalidArgumentError, name):
                            generate(element)

                    # Eigen does not emit span locals or per-matrix template parameters.
                    if name != "Scalar":
                        wf.CppGenerator(wf.CppMatrixTypeBehavior.Eigen).generate(definition)

    def test_python_optional_flag_name_collisions(self):
        scalar = type_info.ScalarType(type_info.NumericType.Float)
        for direction in ("input", "output", "optional_output"):
            with self.subTest(direction=direction):
                desc = wf.FunctionDescription("collision")
                if direction == "input":
                    value = desc.add_input_argument("compute_y", scalar)
                else:
                    value = sym.one
                    desc.add_output_argument("compute_y", direction == "optional_output", value)
                desc.add_output_argument("y", True, value + 1)
                definition = wf.transpile(desc)
                generator = wf.PythonGenerator()
                for generate, element in (
                    (generator.generate, definition),
                    (generator.format, definition.signature),
                ):
                    with self.assertRaisesRegex(exceptions.InvalidArgumentError, "compute_y"):
                        generate(element)

        # Output-argument mode does not emit compute_* flags.
        def output_arguments(compute_y: wf.Vector2):
            return wf.OutputArg(compute_y * 2, "y", is_optional=True)

        wf.generate_function(output_arguments, wf.PythonGenerator(use_output_arguments=True))

    def test_python_module_alias_name_collisions(self):
        scalar = type_info.ScalarType(type_info.NumericType.Float)
        targets = (
            (wf.PythonGeneratorTarget.NumPy, "np"),
            (wf.PythonGeneratorTarget.PyTorch, "th"),
            (wf.PythonGeneratorTarget.JAX, "jnp"),
        )
        for target, alias in targets:
            for name in ("np", "th", "jnp"):
                for direction in ("input", "output", "optional_output"):
                    with self.subTest(target=target, name=name, direction=direction):
                        desc = wf.FunctionDescription("collision")
                        if direction == "input":
                            value = desc.add_input_argument(name, scalar)
                            desc.set_return_value(value + 1)
                        else:
                            desc.add_output_argument(name, direction == "optional_output", sym.one)
                        definition = wf.transpile(desc)
                        generator = wf.PythonGenerator(target=target)
                        if name == alias:
                            with self.assertRaisesRegex(exceptions.InvalidArgumentError, alias):
                                generator.generate(definition)
                        else:
                            generator.generate(definition)

    @staticmethod
    def _run_generators(
        definition: ast.FunctionDefinition | typing.Sequence[ast.FunctionDefinition],
    ):
        """Run the generators just to make sure we don't hit an assertion."""
        if isinstance(definition, ast.FunctionDefinition):
            definition = (definition,)

        for d in definition:
            for generator in [CustomCppGenerator(), wf.RustGenerator()]:
                generator.generate(d)

    def _check_arg(
        self,
        arg: Argument,
        name: str,
        t: type_info.ScalarType | type_info.MatrixType | type_info.CustomType,
        direction: ArgumentDirection,
    ):
        self.assertEqual(name, arg.name)
        self.assertEqual(t, arg.type)
        self.assertEqual(direction, arg.direction)

    def _test_cse_function_description(self, desc: wf.FunctionDescription):
        """
        Run compute_output_expressions and validate that we can re-assemble
        """
        expected_outputs: dict[OutputKey, sym.AnyExpression] = desc.output_expressions()

        params = wf.OptimizationParams()
        params.factorization_passes = 0
        cse_outputs, intermediate_values = wf.cse_function_description(desc, params)

        for key, expected in expected_outputs.items():
            self.assertTrue(key in cse_outputs)
            csed_expr: sym.AnyExpression = cse_outputs[key]

            # TODO: This is not efficient, but good enough for this test for now.
            # subs(...) needs a mode where order is respected to address this.
            for var, val in reversed(intermediate_values):
                csed_expr = sym.subs(csed_expr, target=var, replacement=val)

            # We need to distribute here to check equivalence properly.
            # This is because the substitution order means some constants won't be distributed over
            # additions.
            self.assertIdentical(sym.distribute(expected), sym.distribute(csed_expr))

    def test_func1(self):
        """Test simple function that returns a scalar."""
        desc = wf.create_function_description(func1)
        self.assertIsInstance(desc, wf.FunctionDescription)
        self.assertEqual("func1", desc.name)

        definition = wf.transpile(desc)
        self.assertIsInstance(definition, ast.FunctionDefinition)
        self.assertIsInstance(definition.body, ast.AstSpan)
        self.assertIsInstance(definition.signature, ast.FunctionSignature)

        # Check we can introspect the resulting definition/signature:
        sig = definition.signature
        self.assertEqual("func1", sig.name)
        self.assertEqual(type_info.ScalarType(type_info.NumericType.Float), sig.return_type)

        self._check_arg(
            sig.arguments[0],
            "x",
            type_info.ScalarType(type_info.NumericType.Float),
            ArgumentDirection.Input,
        )
        self._check_arg(
            sig.arguments[1],
            "y",
            type_info.ScalarType(type_info.NumericType.Float),
            ArgumentDirection.Input,
        )
        self._check_arg(
            sig.arguments[2],
            "v",
            type_info.MatrixType(2, 1),
            ArgumentDirection.Input,
        )

        self._run_generators(definition)
        self._test_cse_function_description(desc)

    def test_keyword_only_argument(self):
        def f(x: wf.FloatScalar, *, y: wf.FloatScalar):
            return x + y

        desc = wf.create_function_description(f)
        self.assertEqual(["x", "y"], [arg.name for arg in desc.arguments])
        self.assertEqual(1, len(desc.output_expressions()))
        self._run_generators(wf.transpile(desc))

    def test_none_return(self):
        def f(x: wf.FloatScalar) -> None:
            return None

        desc = wf.create_function_description(f)
        self.assertEqual(["x"], [arg.name for arg in desc.arguments])
        self.assertEqual({}, desc.output_expressions())
        self._run_generators(wf.transpile(desc))

    def test_func2(self):
        """Test function with optional output arguments."""
        desc = wf.create_function_description(func2)
        definition = wf.transpile(desc)
        sig = definition.signature

        self.assertEqual("FunctionDescription('func2', 6 args)", repr(desc))
        self.assertEqual("func2", sig.name)
        self.assertEqual(type_info.ScalarType(type_info.NumericType.Float), sig.return_type)

        self.assertEqual("Argument(x: matrix_type<2, 1>)", repr(sig.arguments[0]))
        self.assertEqual("Argument(z: floating_point)", repr(sig.arguments[2]))
        self._check_arg(
            sig.arguments[0],
            "x",
            type_info.MatrixType(2, 1),
            direction=ArgumentDirection.Input,
        )
        self._check_arg(
            sig.arguments[1],
            "y",
            type_info.MatrixType(2, 1),
            direction=ArgumentDirection.Input,
        )
        self._check_arg(
            sig.arguments[2],
            "z",
            type_info.ScalarType(type_info.NumericType.Float),
            direction=ArgumentDirection.Input,
        )

        # check output args:
        self._check_arg(
            sig.arguments[3],
            "diff_x",
            type_info.MatrixType(1, 2),
            direction=ArgumentDirection.Output,
        )
        self._check_arg(
            sig.arguments[4],
            "diff_y",
            type_info.MatrixType(1, 2),
            direction=ArgumentDirection.Output,
        )
        self._check_arg(
            sig.arguments[5],
            "diff_z",
            type_info.MatrixType(1, 1),
            direction=ArgumentDirection.OptionalOutput,
        )

        self._run_generators(definition=definition)
        self._test_cse_function_description(desc=desc)

    def test_custom_type(self):
        """Test function that uses a custom type."""
        desc = wf.create_function_description(rotate_point)
        definition = wf.transpile(desc)
        sig = definition.signature

        self.assertEqual("rotate_point", sig.name)
        self.assertEqual("p", sig.arguments[1].name)

        ctype = typing.cast(type_info.CustomType, sig.arguments[1].type)
        self.assertIsInstance(ctype, type_info.CustomType)
        self.assertEqual(f"CustomType('Point2d', 2 fields, {repr(Point2d)})", repr(ctype))
        self.assertEqual("Point2d", ctype.name)
        self.assertEqual(Point2d, ctype.python_type)
        self.assertEqual(2, ctype.total_size)
        self.assertEqual("x", ctype.fields[0].name)
        self.assertEqual(type_info.ScalarType(type_info.NumericType.Float), ctype.fields[0].type)
        self.assertEqual("y", ctype.fields[1].name)
        self.assertEqual(type_info.ScalarType(type_info.NumericType.Float), ctype.fields[1].type)

        self._run_generators(definition)
        self._test_cse_function_description(desc)

    def test_forward_custom_type_outputs(self):
        """Forward input structs to return values and required/optional outputs."""

        def forward_point(p: Point2d):
            return [
                wf.ReturnValue(p),
                wf.OutputArg(p, name="out"),
                wf.OutputArg(p, name="optional", is_optional=True),
            ]

        def forward_nested(p: NestedType3):
            return [
                wf.ReturnValue(p),
                wf.OutputArg(p, name="out"),
                wf.OutputArg(p, name="optional", is_optional=True),
            ]

        external = external_functions.declare_external_function(
            "transform_point", arguments=[("p", Point2d)], return_type=Point2d
        )

        def forward_external(p: Point2d):
            result = external(p)
            return [
                wf.ReturnValue(result),
                wf.OutputArg(result, name="out"),
                wf.OutputArg(result, name="optional", is_optional=True),
            ]

        context = {cls.__name__: cls for cls in (Point2d, NestedType1, NestedType2, NestedType3)}
        context[external.name] = lambda p: Point2d(p.x + 1, p.y - 2)
        point = Point2d(1.5, -2.0)
        nested = NestedType3(NestedType1(2.5, -3.0), NestedType2(np.array([[4.0], [5.0]]), 6.0))
        cases = (
            (forward_point, point, point),
            (forward_nested, nested, nested),
            (forward_external, point, Point2d(2.5, -4.0)),
        )
        for func, value, expected in cases:
            for convert_ternaries in (False, True):
                with self.subTest(func=func.__name__, convert_ternaries=convert_ternaries):
                    desc = wf.create_function_description(func)
                    definition = wf.transpile(desc, convert_ternaries=convert_ternaries)
                    wf.CppGenerator(matrix_args=wf.CppMatrixTypeBehavior.Eigen).generate(definition)
                    generated, _ = wf.generate_python(
                        func, context=context, convert_ternaries=convert_ternaries
                    )
                    for compute_optional in (False, True):
                        returned, out, optional = generated(
                            value, compute_optional=compute_optional
                        )
                        for result in (returned, out):
                            np.testing.assert_equal(
                                dataclasses.asdict(expected), dataclasses.asdict(result)
                            )
                        if compute_optional:
                            np.testing.assert_equal(
                                dataclasses.asdict(expected), dataclasses.asdict(optional)
                            )
                        else:
                            self.assertIsNone(optional)

    def test_custom_type_field_shapes(self):
        """Reject invalid matrix fields before flattening can shift their values."""

        @dataclasses.dataclass
        class MatrixFields:
            first: wf.Vector2
            second: wf.Vector2

        cases = (
            (
                MatrixFields(sym.vector(1), sym.vector(2, 3, 4)),
                "MatrixFields",
                "first",
                (1, 1),
            ),
            (
                MatrixFields(sym.vector(1, 2, 3), sym.vector(4)),
                "MatrixFields",
                "first",
                (3, 1),
            ),
            (
                MatrixFields(sym.row_vector(1, 2), sym.vector(3, 4)),
                "MatrixFields",
                "first",
                (1, 2),
            ),
            (
                MatrixFields(sym.vector(1, 2), sym.row_vector(3, 4)),
                "MatrixFields",
                "second",
                (1, 2),
            ),
            (
                NestedType3(
                    NestedType1(sym.one, sym.zero), NestedType2(sym.row_vector(2, 3), sym.one)
                ),
                "NestedType2",
                "v",
                (1, 2),
            ),
        )
        wrappers = {
            "implicit_return": lambda value: value,
            "return_value": wf.ReturnValue,
            "output": lambda value: [wf.OutputArg(value, name="out")],
            "optional_output": lambda value: [wf.OutputArg(value, name="out", is_optional=True)],
        }

        def make_function(value, wrap):
            def invalid():
                return wrap(value)

            return invalid

        for value, type_name, field_name, actual_shape in cases:
            for mode, wrap in wrappers.items():
                with self.subTest(type=type_name, shape=actual_shape, mode=mode):
                    with self.assertRaises(TypeError) as error:
                        wf.create_function_description(make_function(value, wrap))
                    self.assertIn(
                        f"field `{field_name}` on type `{type_name}`", str(error.exception)
                    )
                    self.assertIn("shape (2, 1)", str(error.exception))
                    self.assertIn(f"found {actual_shape}", str(error.exception))

        valid = MatrixFields(sym.vector(1, 2), sym.vector(3, 4))
        generated, _ = wf.generate_python(
            make_function(valid, wf.ReturnValue), context={"MatrixFields": MatrixFields}
        )
        result = generated()
        self.assertEqual([[1.0], [2.0]], result.first.tolist())
        self.assertEqual([[3.0], [4.0]], result.second.tolist())

    def test_opaque_func(self):
        """Test we can customize invocation of a custom function."""
        code = wf.generate_function(opaque_type_func, generator=CustomCppGenerator())
        self.assertEqual(
            "external_func(foo: OpaqueType, bar: floating_point) -> floating_point",
            repr(external_func),
        )
        self.assertTrue("custom::external_func" in code)

    def test_nested_type_func(self):
        """Test we can create a function description for a complicated nested type."""
        desc = wf.create_function_description(nested_type_func)
        definition = wf.transpile(desc)

        ctype = typing.cast(type_info.CustomType, definition.signature.arguments[1].type)
        self.assertIsInstance(ctype, type_info.CustomType)
        self.assertEqual("NestedType3", ctype.name)
        self.assertEqual(NestedType3, ctype.python_type)
        self.assertEqual(5, ctype.total_size)
        self._run_generators(definition)

    def test_boolean_args_disallowed(self):
        """Test that boolean arguments are disallowed."""

        def boolean_arg_func(x: BooleanAnnotation, y: wf.FloatScalar):
            return [
                wf.ReturnValue(5 + y * x),
                wf.OutputArg(x, name="x_out"),
            ]

        self.assertRaises(
            TypeError,
            lambda: wf.generate_function(func=boolean_arg_func, generator=wf.RustGenerator()),
        )

    def test_invalid_types_disallowed(self):
        """Test that invalid dataclasses are caught."""

        def invalid_1(x: InvalidType1):
            return x.foo

        def invalid_2(x: wf.FloatScalar):
            return InvalidType1(x)

        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_1))
        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_2))

        def invalid_3(x: sym.Expr):
            return x + 2

        def invalid_4(x: sym.MatrixExpr):
            return x[0, 0] + x[1, 0]

        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_3))
        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_4))

        def invalid_5(x: InvalidType3) -> InvalidType3:
            return x

        self.assertRaises(TypeError, lambda wf: wf.create_function_description(func=invalid_5))

    def test_non_class_annotation_reports_context(self):
        def f1(x: wf.FloatScalar, y: list[float]):
            return x

        with self.assertRaisesRegex(
            TypeError,
            r"Invalid type used in annotation: `list\[float\]`\. "
            r"This error was thrown while processing: Argument `y` of function `f1`",
        ):
            wf.create_function_description(func=f1)

    def test_incomplete_annotations_disallowed(self):
        """Test that incomplete or invalid type annotations are caught."""

        def invalid_1(x: InvalidScalarAnnotation):
            return x * 5

        def invalid_2(x: InvalidMatrixAnnotation1):
            return x[0] * 2

        def invalid_3(x: InvalidMatrixAnnotation2):
            return sym.cos(x[0, 0])

        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_1))
        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_2))
        self.assertRaises(TypeError, lambda: wf.create_function_description(func=invalid_3))


if __name__ == "__main__":
    unittest.main(verbosity=2)
