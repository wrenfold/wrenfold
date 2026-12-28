"""Generate expressions for cpp_generation_test_2 and rust_generation_test_2."""

import argparse
import dataclasses

import wrenfold as wf
from wrenfold import ast, sym, type_info
from wrenfold.external_functions import declare_external_function


@dataclasses.dataclass
class StructType:
    """A minimal custom type we will return from an external function."""

    x: wf.FloatScalar
    y: wf.FloatScalar


class VectorOfStructs(wf.Opaque):
    """
    This is a placeholder that will be generated as std::vector<StructType> or
    std::vec::Vec<StructType>.
    """


vector_interpolate_access = declare_external_function(
    name="interpolate_access",
    arguments=[("vec", VectorOfStructs), ("x", wf.FloatScalar)],
    return_type=StructType,
)


def lookup_and_compute_inner_product(
    vec: VectorOfStructs,
    a: wf.FloatScalar,
    b: wf.FloatScalar,
):
    """
    A simplified test case that calls a user-provided function to access two elements in a vector,
    then computes the inner product between them.

    This is so we can test: Pass an opaque type to a generated function, and then forward it to an
    external function.
    """
    first = vector_interpolate_access(vec=vec, x=a)
    second = vector_interpolate_access(vec=vec, x=b)
    return first.x * second.x + first.y * second.y


def integer_power(base: wf.FloatScalar, exponent: wf.IntScalar):
    return base**exponent


def seventeenth_power(base: wf.FloatScalar):
    return base**17


def wide_odd_power(base: wf.FloatScalar):
    return base ** (2**53 + 1)


def integer_math(n: wf.IntScalar, x: wf.FloatScalar):
    return sym.sin(n) + sym.log(2) + sym.atan2(x, 1) + sym.atan2(n, x)


def keyword_arguments(ref: wf.FloatScalar, move: wf.Vector2):
    return [
        wf.OutputArg(ref + move[0], name="dyn"),
        wf.OutputArg(StructType(move[1], ref), name="box"),
        wf.OutputArg(move * ref, name="gen", is_optional=True),
    ]


class CustomCppGenerator(wf.CppGenerator):
    def format_call_external_function(self, element: ast.CallExternalFunction) -> str:
        """
        Place our external functions in the `external` namespace.
        """
        args = ", ".join(self.format(x) for x in element.args)
        return f"external::{element.function.name}({args})"

    def format_custom_type(self, element: type_info.CustomType) -> str:
        """
        Place `StructType` in `types` namespace. Format vector name.
        """
        if element.python_type == StructType:
            return f"types::{element.name}"
        elif element.python_type == VectorOfStructs:
            return "std::vector<types::StructType>"
        return self.super_format(element)


class CustomRustGenerator(wf.RustGenerator):
    """
    We need a similar set of customizations for Rust as well.
    """

    def format_call_external_function(self, element: ast.CallExternalFunction) -> str:
        args = ", ".join(self.format(x) for x in element.args)
        return f"crate::external::{element.function.name}({args})"

    def format_custom_type(self, element: type_info.CustomType) -> str:
        if element.python_type == StructType:
            return f"crate::types::{element.name}"
        elif element.python_type == VectorOfStructs:
            return "std::vec::Vec<crate::types::StructType>"
        return self.super_format(element)


def main(args: argparse.Namespace):
    descriptions = [
        wf.create_function_description(
            func=lookup_and_compute_inner_product,
            name="lookup_and_compute_inner_product",
        )
    ]

    definitions = [wf.transpile(d) for d in descriptions]
    if args.language == "cpp":
        generator = CustomCppGenerator()
        code = generator.generate(definitions)
        code = generator.apply_preamble(code=code, namespace="gen")
    else:
        for func in (integer_power, seventeenth_power, wide_odd_power):
            definitions.append(wf.transpile(wf.create_function_description(func)))
        definitions.append(
            wf.transpile(wf.create_function_description(keyword_arguments, name="match"))
        )
        definitions.append(wf.transpile(wf.create_function_description(integer_math)))
        code = CustomRustGenerator().generate(definitions)
        code = CustomRustGenerator.apply_preamble(code=code)

    wf.mkdir_and_write_file(code=code, path=args.output)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="__doc__")
    parser.add_argument("output", type=str, help="Output path")
    parser.add_argument(
        "--language",
        type=str,
        choices=["cpp", "rust"],
        required=True,
        help="Target language.",
    )
    return parser.parse_args()


if __name__ == "__main__":
    main(parse_args())
