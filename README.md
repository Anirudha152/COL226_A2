# COL226 Assignment 2: Vector DSL Type Checker and Interpreter

**Authors:** Anirudha Saraf

## Project Description

This project implements a Domain-Specific Language (DSL) designed for manipulating n-dimensional vectors over a scalar field. The system includes a static Type Checker and a Definitional Interpreter written in OCaml.

The DSL categorizes expressions into three distinct sorts:
* **Boolean:** Logical truth values.
* **Scalar:** Floating-point numbers representing the scalar field.
* **Vector:** n-dimensional lists of floating-point numbers.

A key feature of this DSL is operator overloading, where specific operations (like addition or magnitude) behave differently depending on the types of their operands. The implementation ensures type safety before evaluation and handles runtime errors appropriately.

## Language Specification

### Types
The language supports the following types:
* `Bool`: Boolean values (`T`, `F`).
* `Scalar`: Real numbers (implemented as OCaml `float`).
* `Vector(n)`: Vectors with dimension `n` (implemented as `float list`).

### Operations and Overloading
The DSL supports various operations. The table below outlines the behavior of overloaded operators based on input types.

| Operation | Syntax | Types Supported | Semantics |
| :--- | :--- | :--- | :--- |
| **Addition** | `Add(e1, e2)` | Bool | Logical Disjunction (OR) |
| | | Scalar | Scalar Addition |
| | | Vector | Vector Addition (Element-wise) |
| **Inverse** | `Inv(e)` | Bool | Logical Negation (NOT) |
| | | Scalar | Additive Inverse (Negation) |
| | | Vector | Vector Additive Inverse (Scale by -1) |
| **Scalar Product** | `ScalProd(e1, e2)` | Bool | Logical Conjunction (AND) |
| | | Scalar * Scalar | Scalar Multiplication |
| | | Scalar * Vector | Scaling a Vector |
| **Dot Product** | `DotProd(e1, e2)` | Vector * Vector | Standard Dot Product (Result is Scalar) |
| **Magnitude** | `Mag(e)` | Scalar | Absolute Value |
| | | Vector | Euclidean Norm (L2 Norm) |
| **Angle** | `Angle(e1, e2)` | Vector * Vector | Angle in radians between two vectors |
| **IsZero** | `IsZero(e)` | Bool | Checks if value is `F` |
| | | Scalar | Checks if value is within epsilon of 0.0 |
| | | Vector | Checks if all coordinates are within epsilon of 0.0 |
| **Conditional** | `Cond(c, t, e)` | Bool * Any * Any | If-Then-Else logic |

## Implementation Details

The core logic is divided into the following components:

### 1. Abstract Syntax Tree (AST)
The AST is defined via the `expr` type, encompassing constants (`T`, `F`, `ConstS`, `ConstV`) and the operations listed above.

### 2. Type Checker (`type_of`)
The `type_of` function statically analyzes an expression to determine its type (`Bool`, `Scalar`, or `Vector of int`). It enforces:
* Operand compatibility (e.g., ensuring vector dimensions match for addition).
* Correct return types for overloaded functions.
* Raising of the `Wrong` exception for type mismatches.

### 3. Interpreter (`eval`)
The `eval` function reduces an expression to a value (`B of bool`, `S of float`, or `V of vector`). It performs the actual computation using helper functions for vector arithmetic (e.g., `addv`, `dot_prod`, `scale`).

## Testing

The implementation includes a comprehensive suite of test cases covering:
* **Basic Arithmetic:** Verification of scalar and vector math.
* **Logic Operations:** Boolean algebra correctness.
* **Dimension Safety:** Ensuring operations on vectors of differing dimensions raise appropriate errors.
* **Type Safety:** verifying that invalid type combinations (e.g., adding a Boolean to a Scalar) are caught by the type checker.
* **Edge Cases:** Handling zero vectors and zero magnitude in angle calculations.

## Disclaimer
This code was developed as part of an academic assignment for the COL226 course at IIT Delhi. It is intended for educational purposes and was completed in February 2025, it is no longer being actively updated or maintained, please reach out to me over email or linkedin for any queries. Please cite appropriately if used in research or projects. Please refer to the included report for more details.