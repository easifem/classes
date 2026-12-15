! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

! This code is modified form of the original code located at
! https://github.com/jacopo-chevallard/FortranParser/
!
! Copyright (c) 2000-2008, Roland Schmehl. All rights reserved.
!
! This software is distributable under the BSD license. See the terms of the
! BSD license in the documentation provided with this software.
!
! Fortran 2008 function parser
!
! This is an OOP Fortran 2008 version of the original fparser by
! Roland Schmehl. This simple class
! wrapping of the original fparser has been developed by Jacopo Chevallard,
! and it is available on
! the GitHub repository https://github.com/jacopo-chevallard/FortranParser.
!
! For comments and bug reports, please open an issue on
! https://github.com/jacopo-chevallard/FortranParser/issues
!
! This function parser module is intended for applications
! where a set of mathematical
! fortran-style expressions is specified at runtime and is then
! evaluated for a large
! number of variable values. This is done by compiling the set of
! function strings
! into byte code, which is interpreted efficiently for the various
! variable values.
!
! The source code of the original fparser is
! available from http://fparser.sourceforge.net
!
! Please send comments, corrections or questions
! realtive to the original fparser to its author:
! Roland Schmehl <roland.schmehl@alumni.uni-karlsruhe.de>
!
! The function parser concept is based on a C++ class library written by
! Juha Nieminen <warp@iki.fi> available from
! http://warp.povusers.org/FunctionParser/
!
! The original code is modified to fit into EASIFEM library structure
! and coding standards. the modification is peformed so that
! the code can be used from userfunction class.
! if you are looking for equation parser only please refer to the
! original repository.
! we are thankful to the original author Jacopo Chevallard for creating
! and sharing the code under open source license.

MODULE EquationParser_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE BaseType, ONLY: TypeUserFunctionOpt
USE ExceptionHandler_Class, ONLY: e
USE TxtFile_Class, ONLY: TxtFile_
USE tomlf, ONLY: toml_table

IMPLICIT NONE

PRIVATE

!! We need modName in checking syntax error even in non debug mode
CHARACTER(*), PARAMETER :: modName = "EquationParser"

PUBLIC :: EquationParser
PUBLIC :: EquationParser_Pointer
PUBLIC :: EquationParser_
PUBLIC :: EquationParserPointer_

!----------------------------------------------------------------------------
!                                                            EquationParser_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parser that turns a function string into bytecode and
!   evaluates it
!
! `EquationParser_` reads a function string such as `"a*b + c"` and a
! list of variable names. It compiles the string once into bytecode.
! You can then evaluate the function again and again for different
! values of the variables.
!
! Typical use:
!
! 1. Call `Initiate` with the function string and the variable names.
! 2. Call `Evaluate` with one value for each variable, in the order of
!    the variable names.
! 3. Call `Deallocate` when you no longer need the parser.
!
! `ImportFromToml` initiates the parser from a TOML table instead.
!
! The original code comes from the function parser of Jacopo
! Chevallard.
!
! The components are private. Use the bindings to work with the object.
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/EquationParser_test_1.F90)
!
! See also: [[EquationParser_:Initiate]], [[EquationParser_:Evaluate]],
! [[EquationParserPointer_]]

TYPE :: EquationParser_
  PRIVATE

  INTEGER(I4B), ALLOCATABLE :: byteCode(:)
  !! compiled function, a list of operation codes
  INTEGER(I4B) :: byteCodeSize = 0
  !! number of bytes in `byteCode`
  REAL(DFP), ALLOCATABLE :: immed(:)
  !! numbers that appear in the function string
  INTEGER(I4B) :: immedSize = 0
  !! number of values in `immed`
  REAL(DFP), ALLOCATABLE :: stack(:)
  !! work space used by `Evaluate`
  INTEGER(I4B) :: stackSize = 0
  !! largest depth of the stack that the function needs
  INTEGER(I4B) :: stackPtr = 0
  !! current depth of the stack while compiling
  CHARACTER(len=TypeUserFunctionOpt%maxlen) :: funcString = ''
  !! function string without spaces
  CHARACTER(len=TypeUserFunctionOpt%maxlen) :: funcStringOrig = ''
  !! function string as the user gave it
  CHARACTER(len=TypeUserFunctionOpt%maxVarLen), ALLOCATABLE :: &
    variableNames(:)
  !! names of the variables, in the order of the `Evaluate` values

CONTAINS

  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data stored
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initialize equation parser object
  PROCEDURE, PUBLIC, PASS(obj) :: Evaluate => obj_Evaluate
  !! Evaluate compiled bytecode for given variable values
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of equation parser object
  PROCEDURE, PASS(obj) :: Parse => obj_Parse
  !! Parse function string and compile it into bytecode
  PROCEDURE, PASS(obj) :: Compile => obj_Compile
  !! Compile function string into bytecode
  PROCEDURE, PASS(obj) :: AddCompiledByte => obj_AddCompiledByte
  !! Add compiled byte to bytecode
  PROCEDURE, PASS(obj) :: CompileSubstr => obj_CompileSubstr
  !! Compile substring of function string into bytecode
  PROCEDURE, PASS(obj) :: MathItemIndex => obj_MathItemIndex
  !! Return the bytecode value of a number or a variable
  PROCEDURE, PASS(obj) :: CheckSyntax => obj_CheckSyntax
  !! Check syntax of function string

  ! IO:
  ! @TomlMethods
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate from a TOML table
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Initiate from a named table of a TOML file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Initiate the equation parser from TOML data
END TYPE EquationParser_

!----------------------------------------------------------------------------
!                                                      EquationParserPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Wrapper that holds a pointer to an `EquationParser_` object
!
! Use it to build an array of pointers to parsers, for example one
! parser for each field. Fortran does not allow an array of pointers
! directly.
!
! `ptr` is not associated by default. The owner of the parser must free
! it with `Deallocate` and then `DEALLOCATE` the pointer.
!
! Examples
!
! - [test](|classes|EquationParser/examples/EquationParser_Pointer_test_1.F90)
!
! See also: [[EquationParser_]]

TYPE :: EquationParserPointer_
  TYPE(EquationParser_), POINTER :: ptr => NULL()
  !! pointer to a parser
END TYPE EquationParserPointer_

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary:  Deallocate the data stored in the equation parser object
!
! Frees the bytecode, constants, stack and variable names.
! It also clears the function strings and resets all sizes to zero.
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Initiate the equation parser from a function string
!
! Sets up `obj` so that [[EquationParser_:Evaluate]] can compute the
! function.
!
! 1. It deallocates the old content of `obj`.
! 2. It stores `funcStr` and the variable names `var`.
! 3. It parses and compiles the function string.
!
! @note
! The function string may use only the names in `var` as variables.
! Names are case sensitive; function names such as `sin` are not.
! @endnote
!
! A chain of powers groups from right to left, as in Fortran:
! `2^3^2` is `2^(3^2)`, which is 512.
!
! One sign may follow an operator: `x^-1` is the same as `x^(-1)`.
!
! The parser reads a name as a function when `(` follows it. So a
! variable name may start with a function name, such as `cost`.
!
! @warning
! A name has at most `TypeUserFunctionOpt%maxVarLen` characters.
! The function string has at most `TypeUserFunctionOpt%maxlen`
! characters. Trailing blanks do not count.
!
! A debug build (`DEBUG_VER`) raises an error for longer input. A
! release build cuts it without a message.
! @endwarning
!
! Changes:
!   - 2026-12-15: Chains of powers group from right to left
!   - 2026-12-15: A sign may follow an operator without brackets
!   - 2026-12-15: A variable name may start with a function name
!   - 2026-12-15: Input that is too long raises an error in debug builds
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/Initiate_test_1.F90)
! - [test 2](|classes|EquationParser/examples/Initiate_test_2.F90)
! - [test 3](|classes|EquationParser/examples/Initiate_test_3.F90)
!
! See also: [[EquationParser_:Parse]], [[EquationParser_:Evaluate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, funcStr, var)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
    CHARACTER(LEN=*), INTENT(IN) :: funcStr
    !! function string, for example `"x**2 + y"`
    CHARACTER(LEN=*), DIMENSION(:), INTENT(IN) :: var
    !! names of the variables used in `funcStr`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Constructor@ConstrtuctorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Function that returns an initiated equation parser
!
! Creates an [[EquationParser_]] object from `funcStr` and `var`.
! Call it through the generic name `EquationParser`.
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/EquationParser_test_1.F90)
!
! See also: [[EquationParser_:Initiate]]

INTERFACE
  MODULE FUNCTION Constructor1(funcStr, var) RESULT(ans)
    CHARACTER(LEN=*), INTENT(IN) :: funcStr
    !! function string, for example `"x**2 + y"`
    CHARACTER(LEN=*), DIMENSION(:), INTENT(IN) :: var
    !! names of the variables used in `funcStr`
    TYPE(EquationParser_) :: ans
    !! equation parser object
  END FUNCTION Constructor1
END INTERFACE

INTERFACE EquationParser
  PROCEDURE Constructor1
END INTERFACE EquationParser

!----------------------------------------------------------------------------
!                                             Constructor@ConstrtuctorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Function that returns a pointer to a new equation parser
!
! Allocates a new [[EquationParser_]] object and initiates it with
! `funcStr` and `var`. It returns a pointer to this object.
! Call it through the generic name `EquationParser_Pointer`.
!
! The caller owns the object. Deallocate it when it is no longer needed.
!
! Examples
!
! - [test](|classes|EquationParser/examples/EquationParser_Pointer_test_1.F90)
!
! See also: [[EquationParser_:Initiate]]

INTERFACE
  MODULE FUNCTION Constructor_1(funcStr, var) RESULT(ans)
    CHARACTER(LEN=*), INTENT(IN) :: funcStr
    !! function string, for example `"x**2 + y"`
    CHARACTER(LEN=*), DIMENSION(:), INTENT(IN) :: var
    !! names of the variables used in `funcStr`
    TYPE(EquationParser_), POINTER :: ans
    !! pointer to the new equation parser object
  END FUNCTION Constructor_1
END INTERFACE

INTERFACE EquationParser_Pointer
  PROCEDURE Constructor_1
END INTERFACE EquationParser_Pointer

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-15
! summary: Display the content of equation parser object
!
! Prints `msg`, then the sizes, the function strings, the bytecode,
! the constants, the stack and the variable names of `obj`.
! For each array, it says whether the array is allocated.
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(EquationParser_), INTENT(IN) :: obj
    !! equation parser object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number of the output; default is `stdout`
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Parse@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary:  Parse the function string and compile it into bytecode
!
! Prepares the stored function string and compiles it.
!
! 1. It rewrites the power operator `**` as `^`.
! 2. It removes all spaces from the string.
! 3. It checks the syntax.
! 4. It compiles the string into bytecode.
!
! [[EquationParser_:Initiate]] calls this routine, so you do not need
! to call it yourself.
!
! See also: [[EquationParser_:CheckSyntax]], [[EquationParser_:Compile]]

INTERFACE
  MODULE SUBROUTINE obj_Parse(obj)
    CLASS(EquationParser_) :: obj
    !! equation parser object, with function string and variable names
  END SUBROUTINE obj_Parse
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Evaluate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Evaluate the compiled function for given variable values
!
! Runs the bytecode with the values in `val` and returns the result.
! `val(i)` is the value of the `i`-th variable name given to
! [[EquationParser_:Initiate]].
!
! @note
! These math errors raise an error in a debug build (`DEBUG_VER`):
!
! - division by zero,
! - a negative argument of `sqrt`,
! - a zero or negative argument of `log` or `log10`,
! - an argument outside [-1, 1] for `asin` or `acos`.
!
! A release build does not check them. The result is then the IEEE
! value: infinity or NaN.
! @endnote
!
! Changes:
!   - 2026-12-15: Math errors give the IEEE value in a release build
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/Evaluate_test_1.F90)
! - [test 2](|classes|EquationParser/examples/Evaluate_test_2.F90)
! - [test 3](|classes|EquationParser/examples/Evaluate_test_3.F90)
! - [test 4](|classes|EquationParser/examples/Evaluate_test_4.F90)
! - [test 5](|classes|EquationParser/examples/Evaluate_test_5.F90)
! - [test 6](|classes|EquationParser/examples/Evaluate_test_6.F90)
!
! See also: [[EquationParser_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_Evaluate(obj, val) RESULT(ans)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object, already initiated
    REAL(DFP), DIMENSION(:), INTENT(IN) :: val
    !! values of the variables, one per variable name
    REAL(DFP) :: ans
    !! value of the function
  END FUNCTION obj_Evaluate
END INTERFACE

!----------------------------------------------------------------------------
!                                                        CheckSyntax@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Check the syntax of the function string
!
! Scans the condensed function string and stops with an error when the
! syntax is wrong. It checks for:
!
! - a missing operand or operator,
! - two operators in a row, except one sign after an operator,
! - mismatched or empty parentheses,
! - a wrong number format,
! - a name that is not in the list of variable names.
!
! A function name without its opening parenthesis counts as a variable
! name.
!
! If the syntax is correct, the routine returns without a message.
!
! @note
! The checks run only in a debug build (`DEBUG_VER`). A release build
! does not report syntax errors.
! @endnote
!
! Changes:
!   - 2026-12-15: Accepts one sign after an operator, as in `x^-1`
!   - 2026-12-15: Accepts variable names that start with a function name
!
! See also: [[EquationParser_:Parse]]

INTERFACE
  MODULE SUBROUTINE obj_CheckSyntax(obj)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
  END SUBROUTINE obj_CheckSyntax
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary: Compile the function string into bytecode
!
! Translates the stored function string into bytecode that
! [[EquationParser_:Evaluate]] can run.
!
! 1. It frees any bytecode, constants and stack from an earlier compile.
! 2. It compiles the string once to find the sizes of these arrays.
! 3. It allocates the arrays.
! 4. It compiles the string again and fills the arrays.
!
! Call it on a checked function string without blanks, as made by
! [[EquationParser_:Parse]].
!
! See also: [[EquationParser_:Parse]], [[EquationParser_:Evaluate]]

INTERFACE
  MODULE SUBROUTINE obj_Compile(obj)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
  END SUBROUTINE obj_Compile
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary:  Add one byte to the bytecode of the parser
!
! Increases the bytecode size by one and stores `b` in the new slot.
! The byte is stored only if the bytecode array is already allocated.
! Before that, the call only counts the byte. [[EquationParser_:Compile]]
! relies on this to find the size of the bytecode.
!
! This is an internal helper of the compiler.
!
! See also: [[EquationParser_:Compile]]

INTERFACE
  MODULE SUBROUTINE obj_AddCompiledByte(obj, b)
    CLASS(EquationParser_) :: obj
    !! equation parser object
    INTEGER(I4B), INTENT(IN) :: b
    !! value of the byte to add
  END SUBROUTINE obj_AddCompiledByte
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-14
! summary:  Return the bytecode value of a number or a variable
!
! Reads the item `funcString(b:l)` and returns its bytecode value.
!
! - If the item starts with a digit or a point, it is a number. The
!   routine stores the number as a constant and returns the code for
!   a constant.
! - Otherwise the item is a variable name. The routine returns the code
!   of that variable.
!
! It returns 0 if the name is not in the list of variable names.
!
! The routine writes the constant into the constants array when that
! array exists. Before that, the call counts the constant.
!
! This is an internal helper of the compiler.
!
! See also: [[EquationParser_:CompileSubstr]]

INTERFACE
  MODULE FUNCTION obj_MathItemIndex(obj, b, l) RESULT(ans)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
    INTEGER, INTENT(IN) :: b
    !! first position of the item in the function string
    INTEGER, INTENT(IN) :: l
    !! last position of the item in the function string
    INTEGER(I4B) :: ans
    !! bytecode value of the item, 0 if the item is unknown
  END FUNCTION obj_MathItemIndex
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Compile a part of the function string into bytecode
!
! Compiles the part `funcString(b:l)` and appends its bytes to the
! bytecode. The routine calls itself for each sub-part.
!
! It handles the part in this order.
!
! 1. It skips a leading `+`.
! 2. It drops brackets that enclose the whole part.
! 3. A call `fcn(...)` compiles the argument, then adds the function.
! 4. A leading `-` before a bracket or a function adds a negation
!    after the compiled part.
! 5. Otherwise it looks for a binary operator outside brackets.
!    It tries `+`, `-`, `*`, `/` and `^`, in this order.
!    It takes the last match, or the first match for `^`.
!    It compiles the left and right parts, then adds the operator.
! 6. If nothing matches, the part is a number or a variable. The routine
!    adds its index and a negation if the part starts with `-`.
!
! The routine also updates the stack depth that
! [[EquationParser_:Compile]] needs.
!
! This is an internal helper of the compiler.
!
! Changes:
!   - 2026-12-15: Chains of powers group from right to left
!
! See also: [[EquationParser_:Compile]],
! [[EquationParser_:AddCompiledByte]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE obj_CompileSubstr(obj, b, l)
    CLASS(EquationParser_) :: obj
    !! equation parser object
    INTEGER, INTENT(IN) :: b
    !! first position of the part in the function string
    INTEGER, INTENT(IN) :: l
    !! last position of the part in the function string
  END SUBROUTINE obj_CompileSubstr
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate the equation parser from a TOML table
!
! Reads two keys from `table` and initiates the parser with them.
!
! - `expression` is the function string.
! - `vars` holds the variable names. It is one string or an array of
!   strings.
!
! The order of `vars` is the order of the values you pass to
! [[EquationParser_:Evaluate]].
!
! The routine first frees any earlier content of `obj`.
!
! @note
! In debug builds, a missing `vars` or `expression` key raises an error.
! A name or an expression that is too long also raises an error.
! [[EquationParser_:Initiate]] gives the limits.
! @endnote
!
! @warning
! An array of more than one name in `vars` may keep only the first
! name. The `isScalar` flag that `GetValue` of `TomlUtility` returns is
! never set, so the routine may read it as true. The tests use one name.
! @endwarning
!
! Changes:
!   - 2026-12-15: Input that is too long raises an error in debug builds
!
! Examples
!
! - [test 1](|classes|EquationParser/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|EquationParser/examples/ImportFromToml_test_3.F90)
!
! See also: [[EquationParser_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table with the keys `expression` and `vars`
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate the equation parser from a table of a TOML file
!
! Opens a TOML file, finds the table named `tomlName` and initiates
! the parser from it.
!
! You pass the file as `afile` or by its `filename`.
!
! The table must have the keys `expression` and `vars`.
! [[EquationParser_:ImportFromToml1]] describes them.
!
! Example of a TOML file with two tables:
!
! ```toml
! [parser]
! expression = "a*b + c"
! vars = ["a", "b", "c"]
!
! [heat]
! expression = "exp(-k*t)*sin(x)"
! vars = ["x", "t", "k"]
! ```
!
! With `tomlName="heat"` the parser uses the second table.
!
! @note
! In debug builds, a missing table raises an error.
! @endnote
!
! Examples
!
! - [test 2](|classes|EquationParser/examples/ImportFromToml_test_2.F90)
!
! See also: [[EquationParser_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(EquationParser_), INTENT(INOUT) :: obj
    !! equation parser object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the TOML table that holds the parser data
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! TOML file object
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the TOML file, used when `afile` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! not used by this routine
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE EquationParser_Class
