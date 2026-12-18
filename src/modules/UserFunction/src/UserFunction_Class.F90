! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-12
! summary: Scalar, vector and matrix user-defined functions
!
! Provides [[UserFunction_]] for boundary conditions, material properties
! and other prescribed data. A user function returns a scalar, a vector
! or a matrix.
!
! To use a function:
!
! 1. Call `Initiate` to set the return rank and the argument kind.
! 2. Select a backend with a setter. The backend is a constant, a
!    Fortran callback, a Lua script or an equation parser.
! 3. Evaluate the function with the `Get` methods.
!
! `Get` evaluates one argument tuple. `Get_` writes into storage that the
! caller provides. The rank-specific `GetScalarValue_`, `GetVectorValue_`
! and `GetMatrixValue_` methods also accept a batch, with one tuple per
! column.
!
! The `FEVariable_` evaluators support the argument kinds `Constant`,
! `Space`, `Time` and `SpaceTime`. They do not handle `SolutionDependent`,
! although it is a valid argument code. Lua evaluation needs the library
! built with `USE_LUA`.
!
! Changes:
!   - 2026-10-24: Document the current interfaces and runnable examples.
!
! See also: [[obj_Initiate]], [[obj_ImportFromToml1]]

MODULE UserFunction_Class
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: InterfaceVectorSubroutine
USE BaseType, ONLY: InterfaceMatrixSubroutine
USE BaseType, ONLY: funcopt => TypeUserFunctionOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE

CHARACTER(*), PARAMETER :: NAME_RETURN_TYPE(3) = &
                           ["Scalar", "Vector", "Matrix"]

CHARACTER(*), PARAMETER :: NAME_ARG_TYPE(5) = &
                           ["Constant         ", &
                            "Space            ", &
                            "Time             ", &
                            "SpaceTime        ", &
                            "SolutionDependent"]

PUBLIC :: UserFunction_
PUBLIC :: UserFunctionGetReturnType
PUBLIC :: UserFunctionGetArgType
PUBLIC :: UserFunctionImportFromToml
PUBLIC :: UserFunctionPointer_
PUBLIC :: UserFunctionDeallocate
PUBLIC :: UserFunctionDisplay

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-20
! summary: Store and evaluate a user-defined function
!
! The type stores the name, the initialization status and the return
! and argument codes. It also stores the input and output counts and the
! matrix shape.
!
! Constant values live in fixed-size scalar, vector and matrix storage.
! The active extents are `numReturns` and `returnShape`.
!
! The component `engineID` selects the backend that evaluates the
! function. The backend is a constant, an external callback, a Lua script
! or an equation parser.
!
! - Callback pointers refer to procedures that the caller supplies.
! - `scalarEqParser` holds one expression.
! - `vectorEqParser` and `matrixEqParser` hold one expression per
!   component. The object owns them, and an assignment copies them.
! - Lua uses a script path and a function name. Each object opens its own
!   Lua state.
!
! The flags `isExternalFunc` and `isLuaScript` record the configuration.
! `engineID` alone controls the evaluation.
!
! `Initiate` resets old data and stores the metadata. It does not select
! a backend, so call a matching setter before you evaluate. A matrix
! function needs `returnShape` and a matching `numReturns`.
!
! `TypeUserFunctionOpt` holds the size limits. A vector has at most
! `maxVectorValue` components. A matrix has at most `maxMatrixValue` rows
! and columns.
!
! Finalization calls `DEALLOCATE`.
!
! Changes:
!   - 2026-10-24: Describe storage, backend selection and evaluation.
!   - 2026-12-15: Store the component parsers as allocatable arrays.
!   - 2026-12-15: Size the constant storage with the maximum limits.
!   - 2026-12-15: Add `Copy` and a defined assignment.
!
! See also: [[obj_Initiate]], [[obj_Copy]], [[obj_Deallocate]]

TYPE :: UserFunction_
  PRIVATE
  CHARACTER(funcopt%maxlen) :: name = ""
  !! name of the function
  LOGICAL(LGT) :: isInit = math%no
  !! True after `Initiate` has run
  LOGICAL(LGT) :: isExternalFunc = math%no
  !! True after selecting an external Fortran callback
  LOGICAL(LGT) :: isLuaScript = math%no
  !! True when the function uses a Lua script
  LOGICAL(LGT) :: isLuaStateOpen = math%no
  !! True while `luaState` is open.
  !! The first Lua evaluation opens it.
  !! Closing the state sets it back to false.
  CHARACTER(funcopt%maxlen) :: luaScript = ""
  !! lua script file name
  CHARACTER(funcopt%maxlen) :: luaFunctionName = ""
  !! lua function name
  INTEGER(I4B) :: engineID = math%zero_i
  !! ID for the engine, used internally.
  INTEGER(I4B) :: returnType = math%zero_i
  !! scalar, vector, matrix
  INTEGER(I4B) :: argType = math%zero_i
  !! Constant, Space, Time, SpaceTime or SolutionDependent code
  INTEGER(I4B) :: numArgs = math%zero_i
  !! Number of real inputs in each argument tuple
  INTEGER(I4B) :: numReturns = math%zero_i
  !! Number of returned real components; one for a scalar
  INTEGER(I4B) :: returnShape(2) = math%zero_i
  !! Shape of the return value.
  !! Used when `returnType` is matrix.
  REAL(DFP) :: scalarValue = math%zero
  !! Scalar constant value
  REAL(DFP) :: vectorValue(funcopt%maxVectorValue) = math%zero
  !! Vector constant value
  REAL(DFP) :: matrixValue(funcopt%maxMatrixValue, &
                           funcopt%maxMatrixValue) = math%zero
  !! Matrix constant value
  TYPE(EquationParser_) :: scalarEqParser
  !! Equation parser for scalar function
  TYPE(EquationParser_), ALLOCATABLE :: vectorEqParser(:)
  !! Equation parsers for vector function, one per component
  TYPE(EquationParser_), ALLOCATABLE :: matrixEqParser(:, :)
  !! Equation parsers for matrix function, one per entry
  TYPE(C_PTR) :: luaState = C_NULL_PTR
  !! Lua state kept open across a batch.
  !! Its stack keeps the scalar function.
  PROCEDURE(InterfaceScalarSubroutine), POINTER, NOPASS :: &
    scalarFunction => NULL()
  !! Scalar function pointer
  PROCEDURE(InterfaceVectorSubroutine), POINTER, NOPASS :: &
    vectorFunction => NULL()
  !! vector function pointer
  PROCEDURE(InterfaceMatrixSubroutine), POINTER, NOPASS :: &
    matrixFunction => NULL()
  !! matrix function pointer

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate data
  FINAL :: obj_Final
  !! Invoke object cleanup on finalization
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the user function from the arguments
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy another user function, without its open Lua state
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Assignment calls Copy

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetScalarFunctionPointer => &
    obj_SetScalarFunctionPointer
  !! Set the scalar function pointer
  PROCEDURE, PUBLIC, PASS(obj) :: SetScalarConstantVal => &
    obj_SetScalarConstantVal
  !! Set the constant value for a scalar user function
  PROCEDURE, PUBLIC, PASS(obj) :: SetScalarEquationParser => &
    obj_SetScalarEquationParser
  !! Set the scalar equation parser
  PROCEDURE, PUBLIC, PASS(obj) :: SetVectorFunctionPointer => &
    obj_SetVectorFunctionPointer
  !! Set the Vector function pointer
  PROCEDURE, PUBLIC, PASS(obj) :: SetVectorConstantVal => &
    obj_SetVectorConstantVal
  !! Set the constant value for a vector user function
  PROCEDURE, PUBLIC, PASS(obj) :: SetVectorEquationParser => &
    obj_SetVectorEquationParser
  !! Set the Vector equation parser
  PROCEDURE, PUBLIC, PASS(obj) :: SetMatrixFunctionPointer => &
    obj_SetMatrixFunctionPointer
  !! Set the Matrix function pointer
  PROCEDURE, PUBLIC, PASS(obj) :: SetMatrixConstantVal => &
    obj_SetMatrixConstantVal
  !! Set the constant value for a Matrix user function
  PROCEDURE, PUBLIC, PASS(obj) :: SetMatrixEquationParser => &
    obj_SetMatrixEquationParser
  !! Set the Matrix equation parser
  PROCEDURE, PUBLIC, PASS(obj) :: SetLuaScript => obj_SetLuaScript
  !! Set the lua script in user function
  PROCEDURE, PUBLIC, PASS(obj) :: SetName => obj_SetName
  !! Set name of the function

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetArgType => obj_GetArgType
  !! Get the argument-kind code
  PROCEDURE, PUBLIC, PASS(obj) :: GetReturnType => obj_GetReturnType
  !! Get the scalar, vector or matrix return code
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => obj_GetName
  !! Get name of the function
  PROCEDURE, PUBLIC, PASS(obj) :: GetNumReturns => obj_GetNumReturns
  !! Get the number of returns
  PROCEDURE, PUBLIC, PASS(obj) :: GetReturnShape => obj_GetReturnShape
  !! Get the stored matrix shape (rows, columns)
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns `isInit`
  PROCEDURE, PUBLIC, PASS(obj) :: GetNumArgs => obj_GetNumArgs
  !! Get the number of Args

  ! @GetScalarValueMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetScalarValue1_ => obj_GetScalarValue_1
  !! Evaluate one scalar value
  PROCEDURE, PRIVATE, PASS(obj) :: GetScalarValue2_ => obj_GetScalarValue_2
  !! Evaluate scalar values for argument columns
  GENERIC, PUBLIC :: GetScalarValue_ => GetScalarValue1_, GetScalarValue2_
  !! Evaluate one scalar or a batch in caller storage
  GENERIC, PUBLIC :: Get => GetScalarValue1_
  !! Evaluate a scalar through the general Get interface
  GENERIC, PUBLIC :: Get_ => GetScalarValue1_
  !! Evaluate a scalar in caller storage

  ! @GetVectorValueMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetVectorValue => obj_GetVectorValue
  !! Allocate or resize storage and evaluate a vector
  GENERIC, PUBLIC :: Get => GetVectorValue
  !! Evaluate a vector with allocatable output
  PROCEDURE, PRIVATE, PASS(obj) :: GetVectorValue1_ => obj_GetVectorValue_1
  !! Evaluate one vector in caller storage
  PROCEDURE, PRIVATE, PASS(obj) :: GetVectorValue2_ => obj_GetVectorValue_2
  !! Evaluate one vector per argument column
  GENERIC, PUBLIC :: GetVectorValue_ => GetVectorValue1_, GetVectorValue2_
  !! Evaluate one vector or a batch in caller storage
  GENERIC, PUBLIC :: Get_ => GetVectorValue1_
  !! Evaluate a vector without resizing its output array

  ! @GetMatrixValueMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetMatrixValue => obj_GetMatrixValue
  !! Allocate or resize storage and evaluate a matrix
  GENERIC, PUBLIC :: Get => GetMatrixValue
  !! Evaluate a matrix with allocatable output
  PROCEDURE, PRIVATE, PASS(obj) :: GetMatrixValue1_ => obj_GetMatrixValue_1
  !! Evaluate one matrix in caller storage
  PROCEDURE, PRIVATE, PASS(obj) :: GetMatrixValue2_ => obj_GetMatrixValue_2
  !! Evaluate one matrix per argument column
  GENERIC, PUBLIC :: GetMatrixValue_ => GetMatrixValue1_, GetMatrixValue2_
  !! Evaluate one matrix or a batch in caller storage
  GENERIC, PUBLIC :: Get_ => GetMatrixValue1_
  !! Evaluate a matrix without resizing its output array

  ! @GetFEVariableMethods
  PROCEDURE, PRIVATE, PASS(obj) :: GetFEVariable => obj_GetFEVariable
  !! Build a nodal `FEVariable_` from evaluated values
  PROCEDURE, PRIVATE, PASS(obj) :: GetFEVariable_ => obj_GetFEVariable_
  !! Overwrite a `FEVariable_` with evaluated values
  GENERIC, PUBLIC :: Get => GetFEVariable
  !! Evaluate into a newly built `FEVariable_`
  GENERIC, PUBLIC :: Get_ => GetFEVariable_
  !! Evaluate into an existing `FEVariable_`, replacing its values

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Import from HDF5File
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Export to HDF5File

  ! @TomlMethods
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from toml
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import from toml
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Import user-function configuration from a table or file
END TYPE UserFunction_

!----------------------------------------------------------------------------
!                                                       UserFunctionPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-22
! summary: Hold a polymorphic pointer to a user function
!
! The component `ptr` starts out disassociated. An array of this wrapper
! can refer to separately stored `UserFunction_` targets without copying
! them.
!
! `UserFunctionDeallocate` on an allocatable wrapper array clears the
! associated targets and nullifies the pointers. It does not deallocate
! the targets. The caller owns the targets and their storage.
!
! See also: [[UserFunction_]], [[obj_Deallocate_Ptr_Vector]]
!
TYPE :: UserFunctionPointer_
  CLASS(UserFunction_), POINTER :: ptr => NULL()
  !! Referenced user function. The caller owns the target storage.
END TYPE UserFunctionPointer_

!----------------------------------------------------------------------------
!                               UserFunctionGetReturnType@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Convert a return-type name to its integer code
!
! Returns the integer code of a return type, given its name.
!
! The function reads the first character and ignores case. The
! letters `S`, `V` and `M` give the codes for scalar, vector and matrix
! in `TypeFEVariableOpt`. Any other letter gives -1.
!
! @note
! `name` needs at least one character. The function does not check the
! rest of the name.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - return-type code, or -1 for an unknown initial
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/UserFunctionGetReturnType_test_1.F90)
!
! See also: [[UserFunctionGetArgType]], [[obj_GetReturnType]]

INTERFACE
  MODULE PURE FUNCTION UserFunctionGetReturnType(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! Nonempty return-type name. The function reads its first character.
    INTEGER(I4B) :: ans
    !! `TypeFEVariableOpt` return code, or -1 for an unknown initial
  END FUNCTION UserFunctionGetReturnType
END INTERFACE

!----------------------------------------------------------------------------
!                                  UserFunctionGetArgType@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Convert an argument-kind name to its integer code
!
! Returns the integer code of an argument kind, given its name.
!
! The function reads the first two characters and ignores case. The
! prefixes give these codes in `TypeFEVariableOpt`:
!
! - `CO` gives `Constant`.
! - `TI` gives `Time`.
! - `OT` and `SO` give `SolutionDependent`.
! - `SP` gives `Space` if `LEN_TRIM(name)` is at most 5. Otherwise it
!   gives `SpaceTime`.
!
! Any other prefix gives -1.
!
! @note
! `name` needs at least two characters. The function does not check the
! rest of the name.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - `TypeFEVariableOpt` argument code, or -1
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/UserFunctionGetArgType_test_1.F90)
!
! See also: [[UserFunctionGetReturnType]], [[obj_GetArgType]]

INTERFACE
  MODULE PURE FUNCTION UserFunctionGetArgType(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! Argument-kind name with at least two characters
    INTEGER(I4B) :: ans
    !! `TypeFEVariableOpt` argument code, or -1 for an unknown prefix
  END FUNCTION UserFunctionGetArgType
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetDefaultNumArgs@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Get the default number of arguments of an argument kind
!
! Returns the count that `TypeUserFunctionOpt` stores for `argType`. The
! kind `SolutionDependent` has no default and gives -1.
!
! The function is private to the module. `Initiate` and `ImportFromToml`
! use it.
!
! Returns:
!   ans : INTEGER(I4B) - default number of arguments, or -1
!
! See also: [[GetDefaultNumReturns]], [[obj_Initiate]]

INTERFACE
  MODULE PURE FUNCTION GetDefaultNumArgs(argType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: argType
    !! `TypeFEVariableOpt` argument code
    INTEGER(I4B) :: ans
    !! Default number of arguments, or -1 if there is none
  END FUNCTION GetDefaultNumArgs
END INTERFACE

!----------------------------------------------------------------------------
!                                    GetDefaultNumReturns@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Get the default number of return values of a return type
!
! Returns the count that `TypeUserFunctionOpt` stores for `returnType`. An
! unknown code gives -1.
!
! The function is private to the module. `Initiate` and `ImportFromToml`
! use it.
!
! Returns:
!   ans : INTEGER(I4B) - default number of return values, or -1
!
! See also: [[GetDefaultNumArgs]], [[obj_Initiate]]

INTERFACE
  MODULE PURE FUNCTION GetDefaultNumReturns(returnType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: returnType
    !! `TypeFEVariableOpt` return code
    INTEGER(I4B) :: ans
    !! Default number of return values, or -1 if there is none
  END FUNCTION GetDefaultNumReturns
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Clear user-function data and callback associations
!
! Resets a user function to its empty state.
!
! The routine does these steps:
!
! 1. It closes the Lua state if one is open.
! 2. It resets the flags, the names, the counts, the shape and the
!    constant values.
! 3. It nullifies the callback pointers.
! 4. It clears the scalar parser and frees the component parsers.
! 5. It drops the evaluation backend.
!
! @note
! Initiate the object and select a backend before you reuse it.
! @endnote
!
! Changes:
!   - 2026-12-15: Free the component parsers and reset the backend.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Deallocate_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Deallocate_test_2.F90)
!   copies keep their own parsers
! - [test 3](|classes|UserFunction/examples/Deallocate_test_3.F90)
!   the backend is dropped
!
! See also: [[obj_Initiate]], [[obj_Deallocate_Vector]]

INTERFACE UserFunctionDeallocate
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! User function to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE UserFunctionDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Clean and deallocate an allocatable user-function array
!
! Clears every element of an array of user functions. Then it frees the
! array.
!
! If `obj` is not allocated, the routine does nothing.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate]], [[obj_Deallocate_Ptr_Vector]]

INTERFACE UserFunctionDeallocate
  MODULE SUBROUTINE obj_Deallocate_Vector(obj)
    CLASS(UserFunction_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Array of `UserFunction_` objects to clear and free.
    !! It holds `SIZE(obj)` objects.
  END SUBROUTINE obj_Deallocate_Vector
END INTERFACE UserFunctionDeallocate

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-27
! summary: Clean pointed-to functions and release a pointer-wrapper array
!
! Clears the user functions that an array of wrappers points to. Then it
! frees the array.
!
! For each element with an associated `ptr`, the routine clears the
! target and nullifies `ptr`. If `obj` is not allocated, the routine does
! nothing.
!
! @note
! The routine clears the targets but does not deallocate them. The caller
! owns the target storage.
! @endnote
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Deallocate]], [[UserFunctionPointer_]]

INTERFACE UserFunctionDeallocate
  MODULE SUBROUTINE obj_Deallocate_Ptr_Vector(obj)
    TYPE(UserFunctionPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Wrapper array. The routine clears the targets but does not free
    !! them.
  END SUBROUTINE obj_Deallocate_Ptr_Vector
END INTERFACE UserFunctionDeallocate

!----------------------------------------------------------------------------
!                                                  Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Finalize a user-function object
!
! Clears the object when the object goes out of scope. The routine calls
! `obj%DEALLOCATE`.
!
! Fortran calls this routine by itself. You do not call it.
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(UserFunction_), INTENT(INOUT) :: obj
    !! Object to clear
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Copy@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Copy a user function into another one
!
! Copies `obj2` into `obj`. The assignment `obj = obj2` calls this
! routine.
!
! The routine does these steps:
!
! 1. It closes the Lua state of `obj` if one is open.
! 2. It copies the names, the counts, the shape, the constant values and
!    the backend.
! 3. It copies the equation parsers.
! 4. It points the callbacks of `obj` to the procedures of `obj2`.
!
! The copy does not share the Lua state of `obj2`. It opens its own state
! at the first Lua evaluation. You can clear `obj` and `obj2` in any
! order.
!
! The routine is elemental, so you can also assign arrays of user
! functions.
!
! @note
! An assignment does not allocate an array on the left side. Allocate it
! with the right size first.
! @endnote
!
! @warning
! `ALLOCATE` with `SOURCE=` does not call this routine. Do not use it to
! copy a user function that has an open Lua state.
! @endwarning
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Scalar/Copy_test_1.F90)
!   with a Lua script
! - [test 2](|classes|UserFunction/examples/Deallocate_test_2.F90)
!   with equation parsers
!
! See also: [[obj_Initiate]], [[obj_Deallocate]]

INTERFACE
  MODULE IMPURE ELEMENTAL SUBROUTINE obj_Copy(obj, obj2)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! User function to overwrite
    CLASS(UserFunction_), INTENT(IN) :: obj2
    !! User function to copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Reset a user function and configure its evaluation metadata
!
! Sets up a user function. It stores the name, the return type and the
! argument kind.
!
! The routine first clears the object, then marks it as initiated. It
! does not select a backend. Call a setter for a constant, a callback, an
! expression or a Lua script before you evaluate.
!
! If you omit `numArgs`, the routine uses the default for `argType` from
! `TypeUserFunctionOpt`. If you omit `numReturns`, it uses the default
! for `returnType`. The routine does not infer either default from
! `returnShape`.
!
! A scalar function needs `numReturns` equal to 1. A matrix function
! needs `returnShape`, and `numReturns` must equal the product of its two
! entries.
!
! `TypeUserFunctionOpt` limits the sizes. For a vector, `numReturns` must
! not exceed `maxVectorValue`. For a matrix, each entry of `returnShape`
! must not exceed `maxMatrixValue`.
!
! @note
! For `SolutionDependent`, pass `numArgs`. It has no default count.
! @endnote
!
! @note
! The consistency checks run in `DEBUG_VER` builds.
! @endnote
!
! Formula:
!   For a matrix with shape (r,c),
!   $$ n_{\mathrm{returns}} = r c. $$
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Scalar/Initiate_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Scalar/Initiate_test_2.F90)
!   with a constant value
! - [test 3](|classes|UserFunction/examples/Scalar/Initiate_test_3.F90)
!   with an external Fortran function
! - [test 4](|classes|UserFunction/examples/Scalar/Initiate_test_4.F90)
!   with a Lua script
! - [test 5](|classes|UserFunction/examples/Scalar/Initiate_test_5.F90)
!   with an expression
! - [vector test 1](|classes|UserFunction/examples/Vector/Initiate_test_1.F90)
! - [vector test 2](|classes|UserFunction/examples/Vector/Initiate_test_2.F90)
!   with a constant value
! - [vector test 3](|classes|UserFunction/examples/Vector/Initiate_test_3.F90)
!   with an external Fortran function
! - [vector test 4](|classes|UserFunction/examples/Vector/Initiate_test_4.F90)
!   with a Lua script
! - [vector test 5](|classes|UserFunction/examples/Vector/Initiate_test_5.F90)
!   with an expression
!
! See also: [[obj_Deallocate]], [[obj_SetScalarConstantVal]],
! [[obj_SetScalarFunctionPointer]], [[obj_SetScalarEquationParser]],
! [[obj_SetLuaScript]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, name, returnType, argType, numArgs, &
                                 numReturns, returnShape)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! User function object
    CHARACTER(*), INTENT(IN) :: name
    !! Name of the function
    INTEGER(I4B), INTENT(IN) :: returnType
    !! `TypeFEVariableOpt` code for Scalar, Vector or Matrix
    INTEGER(I4B), INTENT(IN) :: argType
    !! Code for Constant, Space, Time, SpaceTime or SolutionDependent
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numArgs
    !! Real inputs per tuple. The default depends on `argType`.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: numReturns
    !! Returned components. The default depends on `returnType`.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: returnShape(2)
    !! Matrix rows and columns. Required when `returnType` is Matrix.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Get@GetScalarValueMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Evaluate one scalar function value
!
! Computes the value of the scalar function at one input tuple.
! The function can be a constant, an external callback, a Lua function
! or a parsed expression.
!
! Pass `args` in the variable order of the callback or the expression.
! Every backend except a constant needs `args`.
!
! You can call this routine as `Get`, `Get_` or `GetScalarValue_`.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Scalar/GetScalarValue_test_1.F90)
! - [test 3](|classes|UserFunction/examples/Scalar/GetScalarValue_test_3.F90)
! - [test 5](|classes|UserFunction/examples/GetScalarValue_test_5.F90)
!
! See also: [[obj_GetScalarValue_2]], [[obj_SetScalarEquationParser]]
INTERFACE
  MODULE SUBROUTINE obj_GetScalarValue_1(obj, val, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured scalar function
    REAL(DFP), INTENT(INOUT) :: val
    !! Evaluated scalar value
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Input tuple in the variable order of the backend.
    !! `SIZE(args)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetScalarValue_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Get@GetScalarValueMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Evaluate a scalar function for a batch of argument tuples
!
! Evaluates the function once for each column of `args`.
! It writes the results to `val(1:tsize)`, where `tsize` is
! `SIZE(args, 2)`.
!
! The caller provides the output storage. It must hold `tsize` values.
! `args` must have at least `obj%numArgs` rows.
!
! A Lua function loads its Lua state once for the whole batch.
! This needs Lua support in the build.
!
! You can call this routine as `GetScalarValue_`.
!
! Formula:
!   $$ v_j = f(\mathrm{args}(:,j)). $$
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Scalar/GetScalarValue_test_2.F90)
! - [test 4](|classes|UserFunction/examples/Scalar/GetScalarValue_test_4.F90)
! - [test 5](|classes|UserFunction/examples/GetScalarValue_test_5.F90)
!
! See also: [[obj_GetScalarValue_1]]
INTERFACE
  MODULE SUBROUTINE obj_GetScalarValue_2(obj, val, tsize, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured scalar function
    REAL(DFP), INTENT(INOUT) :: val(:)
    !! Output buffer with at least `SIZE(args, 2)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written, equal to `SIZE(args, 2)`
    REAL(DFP), INTENT(IN) :: args(:, :)
    !! Input tuples in columns.
    !! `SIZE(args, 1)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetScalarValue_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Evaluate a vector with allocatable output storage
!
! Evaluates a vector function and returns the result in `val`.
! The routine sizes `val` to `obj%numReturns` before it evaluates.
!
! You can call this routine as `Get` or `GetVectorValue`.
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Vector/Get_test_2.F90)
! - [test 5](|classes|UserFunction/examples/GetVectorValue_test_5.F90)
!
! See also: [[obj_GetVectorValue_1]], [[obj_GetVectorValue_2]]

INTERFACE
  MODULE SUBROUTINE obj_GetVectorValue(obj, val, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured vector function
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! Output vector, sized to `obj%numReturns` on return
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Input tuple in the variable order of the backend.
    !! `SIZE(args)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetVectorValue
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Evaluate one vector in caller-provided storage
!
! Evaluates a vector function at one input tuple and writes the result
! to `val`. The routine does not resize `val`.
!
! `val` must hold at least `obj%numReturns` entries. On return, `tsize`
! is the number of valid entries. An external callback can change it.
!
! Pass `args` in the variable order of the callback or the expression.
! You can leave out `args` when the backend needs no input.
!
! You can call this routine as `Get_` or `GetVectorValue_`.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Vector/GetVectorValue_test_1.F90)
! - [test 3](|classes|UserFunction/examples/Vector/GetVectorValue_test_3.F90)
! - [test 1](|classes|UserFunction/examples/Vector/Get_test_1.F90)
!   with `Get_`
! - [test 5](|classes|UserFunction/examples/GetVectorValue_test_5.F90)
!
! See also: [[obj_GetVectorValue]], [[obj_GetVectorValue_2]]
INTERFACE
  MODULE SUBROUTINE obj_GetVectorValue_1(obj, val, tsize, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured vector function
    REAL(DFP), INTENT(INOUT) :: val(:)
    !! Output buffer.
    !! `SIZE(val)` must be at least `obj%numReturns`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of valid components written to `val`
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Input tuple in the variable order of the backend.
    !! `SIZE(args)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetVectorValue_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Evaluate one vector per argument column
!
! Evaluates a vector function once for each column of `args`.
! Each result goes to the matching column of `val`.
! The routine does not resize `val`.
!
! On return, `ncol` is `SIZE(args, 2)`. `nrow` is the number of
! components of the last evaluation. Do not read `nrow` after an empty
! batch.
!
! You can call this routine as `GetVectorValue_`. The general `Get_`
! does not accept this form.
!
! Formula:
!   $$ \mathrm{val}(:,j) = f(\mathrm{args}(:,j)). $$
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Vector/GetVectorValue_test_2.F90)
! - [test 4](|classes|UserFunction/examples/Vector/GetVectorValue_test_4.F90)
! - [test 5](|classes|UserFunction/examples/GetVectorValue_test_5.F90)
!
! See also: [[obj_GetVectorValue_1]]
INTERFACE
  MODULE SUBROUTINE obj_GetVectorValue_2(obj, val, nrow, ncol, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured vector function
    REAL(DFP), INTENT(INOUT) :: val(:, :)
    !! Output columns.
    !! Its shape must be at least `(obj%numReturns, SIZE(args, 2))`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the component count of the last evaluation.
    !! `ncol` is `SIZE(args, 2)`.
    REAL(DFP), INTENT(IN) :: args(:, :)
    !! Input tuples in columns.
    !! `SIZE(args, 1)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetVectorValue_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Evaluate a matrix with allocatable output storage
!
! Evaluates a matrix function and returns the result in `val`.
! The routine sizes `val` to `obj%returnShape` before it evaluates.
!
! You can call this routine as `Get` or `GetMatrixValue`.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetMatrixConstantVal_test_1.F90)
!   constant matrix
! - [test 1](|classes|UserFunction/examples/SetMatrixFunctionPointer_test_1.F90)
!   external callback
! - [test 1](|classes|UserFunction/examples/SetMatrixEquationParser_test_1.F90)
!   parsed expressions
!
! See also: [[obj_GetMatrixValue_1]], [[obj_GetMatrixValue_2]]

INTERFACE
  MODULE SUBROUTINE obj_GetMatrixValue(obj, val, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured matrix function
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: val(:, :)
    !! Output matrix, sized to `obj%returnShape` on return
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Input tuple in the variable order of the backend.
    !! `SIZE(args)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetMatrixValue
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-13
! summary: Evaluate one matrix in caller-provided storage
!
! Evaluates a matrix function at one input tuple and writes the result
! to `val`. The routine does not resize `val`.
!
! Each extent of `val` must be at least the matching entry of
! `obj%returnShape`. Constant and parsed functions use `obj%returnShape`
! for `nrow` and `ncol`. An external callback sets them itself.
!
! A Lua function returns a flat list of numbers. The routine fills the
! matrix from that list in column-major order. This needs Lua support
! in the build.
!
! You can call this routine as `Get_` or `GetMatrixValue_`.
!
! Formula:
!   Lua component k maps to row i and column j for r output rows:
!   $$ k = i + (j-1)r. $$
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetMatrixConstantVal_test_1.F90)
!   constant matrix
! - [test 1](|classes|UserFunction/examples/SetMatrixFunctionPointer_test_1.F90)
!   external callback
! - [test 1](|classes|UserFunction/examples/SetMatrixEquationParser_test_1.F90)
!   parsed expressions
!
! See also: [[obj_GetMatrixValue]], [[obj_GetMatrixValue_2]]
INTERFACE
  MODULE SUBROUTINE obj_GetMatrixValue_1(obj, val, nrow, ncol, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured matrix function
    REAL(DFP), INTENT(INOUT) :: val(:, :)
    !! Output matrix.
    !! Each extent must be at least that of `obj%returnShape`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of valid rows and columns written to `val`
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Input tuple in the variable order of the backend.
    !! `SIZE(args)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetMatrixValue_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Get_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-13
! summary: Evaluate a matrix for each argument column
!
! Evaluates a matrix function once for each column of `args`.
! Each result goes to the plane `val(:, :, j)`.
! The routine does not resize `val`.
!
! On return, `dim3` is `SIZE(args, 2)`. `dim1` and `dim2` are the rows
! and columns of the last evaluation. Do not read them after an empty
! batch.
!
! You can call this routine as `GetMatrixValue_`.
!
! Formula:
!   $$ \mathrm{val}(:,:,j) = f(\mathrm{args}(:,j)). $$
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetMatrixConstantVal_test_1.F90)
!   constant matrix
! - [test 1](|classes|UserFunction/examples/SetMatrixFunctionPointer_test_1.F90)
!   external callback
! - [test 1](|classes|UserFunction/examples/SetMatrixEquationParser_test_1.F90)
!   parsed expressions
!
! See also: [[obj_GetMatrixValue_1]]
INTERFACE
  MODULE SUBROUTINE obj_GetMatrixValue_2(obj, val, dim1, dim2, dim3, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured matrix function
    REAL(DFP), INTENT(INOUT) :: val(:, :, :)
    !! Output matrices, one in each plane of the third dimension.
    !! `SIZE(val, 3)` must be at least `SIZE(args, 2)`.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! Rows and columns of the last matrix, and `SIZE(args, 2)`
    REAL(DFP), INTENT(IN) :: args(:, :)
    !! Input tuples in columns.
    !! `SIZE(args, 1)` must be at least `obj%numArgs`.
  END SUBROUTINE obj_GetMatrixValue_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Evaluate a function and construct a nodal FEVariable_
!
! Evaluates the function and builds a nodal `FEVariable_` from the
! values. The result goes to `fevar`.
!
! The argument kind of the function decides which sampling arrays you
! must pass.
!
! - `Constant` needs no sampling array.
! - `Space` needs `xij`.
! - `Time` needs `times`.
! - `SpaceTime` needs both. It evaluates every point at every time.
!
! Each column of `xij` is one spatial point. For a scalar function
! of `SpaceTime`, the result has a point axis and then a time axis.
! For a vector or matrix function, the component axes come first.
!
! The kind `SolutionDependent` is not supported.
!
! @note
! For `SpaceTime`, the argument tuple holds the rows of `xij` first. The
! time fills every entry after them. `obj%numArgs` must be at least
! `SIZE(xij, 1) + 1`.
! @endnote
!
! You can call this routine as `Get`.
!
! Changes:
!   - 2026-12-15: Keep the time argument of a matrix `SpaceTime` function.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Scalar/GetFEVariable_test_1.F90)
! - [test 3](|classes|UserFunction/examples/GetFEVariable_test_3.F90)
! - [test 4](|classes|UserFunction/examples/GetFEVariable_test_4.F90)
! - [test 5](|classes|UserFunction/examples/GetFEVariable_test_5.F90)
!   matrix function of `SpaceTime`
!
! See also: [[obj_GetFEVariable_]], [[obj_GetScalarValue_2]]

INTERFACE
  MODULE SUBROUTINE obj_GetFEVariable(obj, fevar, xij, times)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured function with a supported argument kind and return rank
    TYPE(FEVariable_), INTENT(INOUT) :: fevar
    !! Output nodal variable, built from the evaluated values
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! Spatial points in columns.
    !! Required for `Space` and `SpaceTime`.
    !! `SIZE(xij, 2)` is the number of points.
    REAL(DFP), INTENT(IN), OPTIONAL :: times(:)
    !! Sampling times.
    !! Required for `Time` and `SpaceTime`.
    !! `SIZE(times)` is the number of times.
  END SUBROUTINE obj_GetFEVariable
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Evaluate values and set an FEVariable_ without accumulation
!
! Evaluates the function and stores the values in an existing
! `FEVariable_`. It follows the same rules as [[obj_GetFEVariable]],
! but it overwrites `fevar` instead of building a new one.
!
! The stored values replace the old ones. They are not added to them.
! Pass a `fevar` that is compatible with the function.
!
! The routine can still allocate temporary arrays inside.
!
! Pass `xij` for `Space` and `SpaceTime`. Pass `times` for `Time` and
! `SpaceTime`.
!
! You can call this routine as `Get_`.
!
! Changes:
!   - 2026-12-15: Keep the time argument of a matrix `SpaceTime` function.
!   - 2026-12-15: Accept a scalar `SpaceTime` function with more than four
!     arguments.
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Scalar/GetFEVariable_test_2.F90)
! - [test 4](|classes|UserFunction/examples/GetFEVariable_test_4.F90)
! - [test 5](|classes|UserFunction/examples/GetFEVariable_test_5.F90)
!   matrix function of `SpaceTime`
! - [test 6](|classes|UserFunction/examples/GetFEVariable_test_6.F90)
!   scalar function of `SpaceTime` with five arguments
!
! See also: [[obj_GetFEVariable]]

INTERFACE
  MODULE SUBROUTINE obj_GetFEVariable_(obj, fevar, xij, times)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Configured function with a supported argument kind and return rank
    TYPE(FEVariable_), INTENT(INOUT) :: fevar
    !! Destination variable.
    !! The routine overwrites its old values.
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! Spatial points in columns.
    !! Required for `Space` and `SpaceTime`.
    !! `SIZE(xij, 2)` is the number of points.
    REAL(DFP), INTENT(IN), OPTIONAL :: times(:)
    !! Sampling times.
    !! Required for `Time` and `SpaceTime`.
    !! `SIZE(times)` is the number of times.
  END SUBROUTINE obj_GetFEVariable_
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetArgType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Get the stored argument-kind code
!
! Returns the argument kind of the function.
! The code is one of the `TypeFEVariableOpt` options, such as `Constant`,
! `Space`, `Time` or `SpaceTime`.
! The routine does not evaluate the function.
!
! Returns:
!   ans : INTEGER(I4B) - argument-kind code
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/GetArgType_test_1.F90)
!
! See also: [[UserFunctionGetArgType]], [[obj_Initiate]]

INTERFACE
  MODULE PURE FUNCTION obj_GetArgType(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    INTEGER(I4B) :: ans
    !! Argument-kind code
  END FUNCTION obj_GetArgType
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetReturnType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-26
! summary: Get the stored return-type code
!
! Returns the return type of the function.
! The code is the `Scalar`, `Vector` or `Matrix` option of
! `TypeFEVariableOpt`.
! The routine does not evaluate the function.
!
! Returns:
!   ans : INTEGER(I4B) - return-type code
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/GetArgType_test_1.F90)
!
! See also: [[UserFunctionGetReturnType]], [[obj_GetNumReturns]]

INTERFACE
  MODULE PURE FUNCTION obj_GetReturnType(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    INTEGER(I4B) :: ans
    !! Return-type code
  END FUNCTION obj_GetReturnType
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-23
! summary: Get the function name without trailing blanks
!
! Returns the name of the function.
! The result has no trailing blanks.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - function name
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetName_test_1.F90)
!
! See also: [[obj_SetName]], [[obj_Initiate]]

INTERFACE
  MODULE PURE FUNCTION obj_GetName(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    CHARACTER(:), ALLOCATABLE :: ans
    !! Function name with trailing blanks removed
  END FUNCTION obj_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetNumReturns@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Get the number of real components the function returns
!
! Returns the number of real components in one result.
! A scalar function returns one component by default.
! A matrix function returns the product of the two entries of
! `returnShape`.
! The routine does not evaluate the function.
!
! Returns:
!   ans : INTEGER(I4B) - number of returned components
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/GetArgType_test_1.F90)
!
! See also: [[obj_GetReturnType]], [[obj_GetReturnShape]]

INTERFACE
  MODULE PURE FUNCTION obj_GetNumReturns(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    INTEGER(I4B) :: ans
    !! Number of returned real components
  END FUNCTION obj_GetNumReturns
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetNumArgs@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-12
! summary: Get the number of real inputs per evaluation
!
! Returns the number of real values in one argument tuple.
! The routine does not evaluate the function.
!
! Returns:
!   ans : INTEGER(I4B) - number of inputs per evaluation
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/GetArgType_test_1.F90)
!
! See also: [[obj_GetArgType]], [[obj_Initiate]]

INTERFACE
  MODULE PURE FUNCTION obj_GetNumArgs(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    INTEGER(I4B) :: ans
    !! Number of real inputs per evaluation
  END FUNCTION obj_GetNumArgs
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetReturnShape@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-13
! summary: Get the matrix return shape
!
! Returns the number of rows and columns of a matrix result.
! For a scalar or vector function the shape is zero.
!
! Returns:
!   ans : INTEGER(I4B)(2) - number of rows and columns
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/GetArgType_test_1.F90)
!
! See also: [[obj_GetNumReturns]], [[obj_Initiate]]

INTERFACE
  MODULE PURE FUNCTION obj_GetReturnShape(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    INTEGER(I4B) :: ans(2)
    !! Number of rows and columns
  END FUNCTION obj_GetReturnShape
END INTERFACE

!----------------------------------------------------------------------------
!                                                     IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-29
! summary: Check whether the function is initiated
!
! Returns `.TRUE.` after a successful `Initiate`.
! The result does not tell whether the function has an evaluation
! backend.
! `Deallocate` makes the result `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for an initiated object
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/GetArgType_test_1.F90)
! - [test 1](|classes|UserFunction/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! User function to query
    LOGICAL(LGT) :: ans
    !! `.TRUE.` for an initiated object
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-20
! summary: Display function metadata and backend configuration
!
! Prints `msg` and the initialization flag.
! For an initiated object, it also prints these items.
! - the name
! - the number of arguments and returns
! - the return type and the argument kind
! - the data of the evaluation backend
! Without `unitNo`, it writes to the default output unit.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Display_test_1.F90)
!
! See also: [[obj_Display_Vector]], [[obj_Display_Ptr_Vector]]

INTERFACE UserFunctionDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! Object to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Heading printed before the data
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! Output unit; the default is the standard output unit
  END SUBROUTINE obj_Display
END INTERFACE UserFunctionDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Display every element of a user-function array
!
! Displays each element of `obj` with [[obj_Display]].
! Each heading is `msg` followed by the element index.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Display_test_1.F90)
!
! See also: [[obj_Display]], [[obj_Display_Ptr_Vector]]

INTERFACE UserFunctionDisplay
  MODULE SUBROUTINE obj_Display_Vector(obj, msg, unitNo)
    TYPE(UserFunction_), INTENT(INOUT) :: obj(:)
    !! Array of user functions to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Base heading; the routine appends the element index
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! Output unit; the default is the standard output unit
  END SUBROUTINE obj_Display_Vector
END INTERFACE UserFunctionDisplay

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-27
! summary: Display the targets of a pointer-wrapper array
!
! Prints `msg` and the association status of each wrapper in `obj`.
! It then displays each associated target with [[obj_Display]].
! Each heading is `msg` followed by the element index.
! A disassociated wrapper has no target. The routine prints no
! function data for it.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Display_test_1.F90)
!
! See also: [[obj_Display]], [[UserFunctionPointer_]]

INTERFACE UserFunctionDisplay
  MODULE SUBROUTINE obj_Display_Ptr_Vector(obj, msg, unitNo)
    TYPE(UserFunctionPointer_), INTENT(INOUT) :: obj(:)
    !! Pointer wrappers to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Base heading; the routine appends the element index
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! Output unit; the default is the standard output unit
  END SUBROUTINE obj_Display_Ptr_Vector
END INTERFACE UserFunctionDisplay

!----------------------------------------------------------------------------
!                                                           Import@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-20
! summary: Import a constant function from HDF5
!
! Reads a constant user function from an HDF5 file.
! The file must already be open for reading.
!
! The routine reads these datasets under `group`:
!
! 1. `name`, `returnType` and `argType`.
! 2. `isExternalFunc`, if it exists. The default is false.
! 3. The constant value dataset for the return type: `scalarValue`,
!    `vectorValue` or `matrixValue`, if it exists.
!
! @note
! The routine imports constant functions that do not use an external
! callback. Debug builds check this.
! @endnote
!
! The routine calls `Initiate` with the stored name and types, so any
! old content of `obj` is lost. `numReturns` is 1 for a scalar and the
! size of the stored value for a vector. A matrix takes `returnShape`
! from the shape of `matrixValue`, which must exist. It then sets the
! constant value, which selects the constant backend. `obj` need not be
! initiated before the import.
!
! Changes:
!   - 2026-12-18: Calls `Initiate` and restores `numReturns`,
!     `returnShape` and the constant backend (#1733).
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Import_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Import_test_2.F90)
! - [test 3](|classes|UserFunction/examples/Import_test_3.F90)
!   import into a function that was never initiated
!
! See also: [[obj_Export]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Destination function; it is initiated again
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file already open for reading
    CHARACTER(*), INTENT(IN) :: group
    !! Parent path of the datasets; an empty string selects the root
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Configure a user function from a TOML table
!
! Configures a user function from a TOML table.
! The routine first clears `obj` and marks it as initiated.
!
! The table holds these keys:
!
! 1. `name`. The default is `UserFunction`.
! 2. `returnType` and `argType`. Both strings must be present.
! 3. The counts of arguments and return values, and for a matrix the
!    `returnShape`. All are optional.
!
! If a count is missing, the routine uses the same defaults as
! `Initiate`. For a matrix, give the counts yourself so that they match
! the shape.
!
! The table also selects one backend, in this order.
!
! 1. `luaScript` with `luaFunctionName` selects a Lua script.
! 2. A value of the right rank selects a constant.
! 3. `equationParser = true` with `vars` and an expression selects one
!    expression per component. A false value has the same effect as a
!    missing key.
!
! A later step can replace the engine chosen by an earlier one. Give
! one backend. A vector expression is an array. A matrix expression
! is an array of rows that matches `returnShape`, for example
! `expression = [["x", "2*x"], ["3*x", "4*x"]]`.
!
! Changes:
!   - 2026-10-24: Document table schema and backend selection.
!   - 2026-12-15: Ignore the expression when `equationParser` is false.
!   - 2026-12-15: Read matrix expressions. A matrix needs no `value`.
!
! See also: [[obj_ImportFromToml2]], [[obj_Initiate]]

INTERFACE UserFunctionImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Function to configure; the routine clears its earlier state
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table with the metadata and backend keys
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE UserFunctionImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Load a named TOML table and import its function configuration
!
! Configures a user function from a table in a TOML file.
!
! The routine does these steps.
!
! 1. It reads the TOML file.
! 2. It takes the top-level table named `tomlName`.
! 3. It configures `obj` from that table, as [[obj_ImportFromToml1]]
!    does.
!
! Give the file either as `filename` or as `afile`.
!
! Changes:
!   - 2026-12-15: Print the table if `printToml` is true.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Scalar/ImportFromToml_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Scalar/ImportFromToml_test_2.F90)
! - [test 3](|classes|UserFunction/examples/Scalar/ImportFromToml_test_3.F90)
! - [test 4](|classes|UserFunction/examples/Scalar/ImportFromToml_test_4.F90)
! - [test 1](|classes|UserFunction/examples/Vector/ImportFromToml_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Vector/ImportFromToml_test_2.F90)
! - [test 3](|classes|UserFunction/examples/Vector/ImportFromToml_test_3.F90)
! - [test 4](|classes|UserFunction/examples/Vector/ImportFromToml_test_4.F90)
! - [test 5](|classes|UserFunction/examples/ImportFromToml_test_5.F90)
! - [test 6](|classes|UserFunction/examples/ImportFromToml_test_6.F90)
!   with `equationParser = false`
! - [test 7](|classes|UserFunction/examples/ImportFromToml_test_7.F90)
!   with a matrix of expressions
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Function to configure; the routine replaces its earlier state
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the top-level table that holds the function
    TYPE(TxtFile_), INTENT(INOUT), OPTIONAL :: afile
    !! Readable input file, an alternative to `filename`
    CHARACTER(*), INTENT(IN), OPTIONAL :: filename
    !! Path of the TOML file, an alternative to `afile`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: printToml
    !! If true, print the table before the import. The default is false.
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Export@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-20
! summary: Write constant-function fields to HDF5
!
! Writes a constant user function to an HDF5 file.
! The file must already be open for writing.
!
! The routine writes these datasets under `group`:
!
! 1. `name`, `isExternalFunc`, `returnType` and `argType`.
! 2. The constant value for the return type: `scalarValue`,
!    `vectorValue` or `matrixValue`.
!
! @note
! The routine exports constant functions that do not use an external
! callback. Debug builds check this.
! @endnote
!
! This is not a full checkpoint. The routine does not write callbacks,
! scripts, expressions, `engineID`, `isInit`, the counts or
! `returnShape`.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Export_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Export_test_2.F90)
! - [test 3](|classes|UserFunction/examples/Export_test_3.F90)
!
! See also: [[obj_Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(UserFunction_), INTENT(IN) :: obj
    !! Constant function to write
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file already open for writing
    CHARACTER(*), INTENT(IN) :: group
    !! Parent path of the datasets; an empty string selects the root
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          SetName@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-08-14
! summary: Set the stored function name
!
! Sets the name of the function.
!
! The name has a fixed length of `TypeUserFunctionOpt%maxlen`
! characters. The routine cuts a longer name and pads a shorter name
! with blanks. The routine does not initiate `obj` and does not change its
! evaluation backend.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetName_test_1.F90)
!
! See also: [[obj_GetName]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetName(obj, name)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Function to rename
    CHARACTER(*), INTENT(IN) :: name
    !! New name; the routine cuts or pads it to the fixed name length
  END SUBROUTINE obj_SetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetLuaScript@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select a Lua script and function for evaluation
!
! Makes the function evaluate a Lua script.
! The routine stores the script path and the function name. It then
! selects the Lua engine.
!
! Call `Initiate` first, with `numArgs`, `numReturns` and, for a matrix,
! `returnShape` set to match the Lua function. The routine does not load
! or check the script. Evaluation loads the script. This needs a
! library built with `USE_LUA`.
!
! The Lua function takes the inputs as separate real arguments. It
! returns the outputs as separate numbers. For a matrix, it returns the
! entries in column-major order.
!
! @note
! If a Lua state is already open on `obj`, the routine closes it.
! @endnote
!
! Examples
!
! - [test 4](|classes|UserFunction/examples/Scalar/Initiate_test_4.F90)
! - [test 4](|classes|UserFunction/examples/Vector/Initiate_test_4.F90)
! - [test 1](|classes|UserFunction/examples/Vector/GetVectorValue_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetMatrixValue_1]]

INTERFACE
  MODULE SUBROUTINE obj_SetLuaScript(obj, luaScript, luaFunctionName)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated function with its argument and return counts set
    CHARACTER(*), INTENT(IN) :: luaScript
    !! Path of the Lua script, loaded at evaluation time
    CHARACTER(*), INTENT(IN) :: luaFunctionName
    !! Name of the global Lua function to call
  END SUBROUTINE obj_SetLuaScript
END INTERFACE

!----------------------------------------------------------------------------
!                                            SetScalarConstantVal@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Set the constant value for a scalar user function
!
! Stores a constant value and selects the constant engine.
!
! Initiate `obj` with a scalar return type first. Use the `Constant`
! argument type for a function without inputs.
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Scalar/Initiate_test_2.F90)
! - [test 5](|classes|UserFunction/examples/GetScalarValue_test_5.F90)
!
! See also: [[obj_Initiate]], [[obj_GetScalarValue_1]]

INTERFACE
  MODULE SUBROUTINE obj_SetScalarConstantVal(obj, val)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated scalar function
    REAL(DFP), INTENT(IN) :: val
    !! Constant value of the function
  END SUBROUTINE obj_SetScalarConstantVal
END INTERFACE

!----------------------------------------------------------------------------
!                                        SetScalarFunctionPointer@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select an external scalar Fortran callback
!
! Makes the function call an external scalar Fortran procedure.
! The routine marks the function as external and selects the external
! engine.
!
! Initiate `obj` with a scalar return type first. The procedure must
! match `InterfaceScalarSubroutine`. The routine stores the pointer. It
! does not copy the procedure.
!
! @warning
! The target of `func` must stay valid for as long as `obj` uses it.
! @endwarning
!
! Examples
!
! - [test 3](|classes|UserFunction/examples/Scalar/Initiate_test_3.F90)
! - [test 5](|classes|UserFunction/examples/GetScalarValue_test_5.F90)
!
! See also: [[obj_GetScalarValue_1]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetScalarFunctionPointer(obj, func)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated scalar function
    PROCEDURE(InterfaceScalarSubroutine), POINTER, INTENT(INOUT) :: func
    !! Associated pointer to the scalar procedure
  END SUBROUTINE obj_SetScalarFunctionPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                         SetScalarEquationParser@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select a parsed scalar expression for evaluation
!
! Makes the function evaluate a scalar math expression.
! The routine parses `funcStr` and selects the parser engine.
!
! Initiate `obj` as a scalar function first, with `numArgs` equal to
! `SIZE(var)`. At evaluation, `args(i)` is the value of `var(i)`.
!
! Examples
!
! - [test 5](|classes|UserFunction/examples/Scalar/Initiate_test_5.F90)
! - [test 5](|classes|UserFunction/examples/GetScalarValue_test_5.F90)
!
! See also: [[obj_GetScalarValue_1]], [[obj_SetVectorEquationParser]]

INTERFACE
  MODULE SUBROUTINE obj_SetScalarEquationParser(obj, funcStr, var)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated scalar function with `numArgs` equal to `SIZE(var)`
    CHARACTER(LEN=*), INTENT(IN) :: funcStr
    !! Scalar math expression to parse
    CHARACTER(LEN=*), DIMENSION(:), INTENT(IN) :: var
    !! Variable names, in the order of the evaluation `args`
  END SUBROUTINE obj_SetScalarEquationParser
END INTERFACE

!----------------------------------------------------------------------------
!                                             SetVectorConstantVal@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Set the constant value for a vector user function
!
! Stores a constant vector and selects the constant engine.
! The routine copies the first `numReturns` entries of `val`.
!
! Initiate `obj` with a vector return type first. `numReturns` must not
! exceed `TypeUserFunctionOpt%maxVectorValue`.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetVectorConstantVal_test_1.F90)
!   more than three components
! - [test 2](|classes|UserFunction/examples/Vector/Initiate_test_2.F90)
! - [test 1](|classes|UserFunction/examples/Vector/Get_test_1.F90)
! - [test 2](|classes|UserFunction/examples/Vector/Get_test_2.F90)
! - [test 1](|classes|UserFunction/examples/Deallocate_test_1.F90)
!
! See also: [[obj_GetVectorValue_1]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetVectorConstantVal(obj, val)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated vector function
    REAL(DFP), INTENT(IN) :: val(:)
    !! Constant components; the routine copies the first `numReturns`.
    !! `SIZE(val) >= numReturns`
  END SUBROUTINE obj_SetVectorConstantVal
END INTERFACE

!----------------------------------------------------------------------------
!                                        SetVectorFunctionPointer@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select an external vector Fortran callback
!
! Makes the function call an external vector Fortran procedure.
! The routine marks the function as external and selects the external
! engine.
!
! Initiate `obj` with a vector return type first. The procedure must
! match `InterfaceVectorSubroutine`. The routine stores the pointer. It
! does not copy the procedure.
!
! The procedure writes the components to `ans` and sets `tsize` to the
! number of components. This number must not exceed the size of the
! output array of the caller.
!
! @warning
! The target of `func` must stay valid for as long as `obj` uses it.
! @endwarning
!
! Examples
!
! - [test 3](|classes|UserFunction/examples/Vector/Initiate_test_3.F90)
! - [test 5](|classes|UserFunction/examples/GetVectorValue_test_5.F90)
!
! See also: [[obj_GetVectorValue_1]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetVectorFunctionPointer(obj, func)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated vector function
    PROCEDURE(InterfaceVectorSubroutine), POINTER, INTENT(IN) :: func
    !! Associated pointer to the vector procedure
  END SUBROUTINE obj_SetVectorFunctionPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                         SetVectorEquationParser@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select one parsed expression per vector component
!
! Makes the function evaluate one math expression for each vector
! component. Component `i` of the result comes from `funcStr(i)`.
!
! Initiate `obj` with a vector return type first.
! Set `numReturns` to `SIZE(funcStr)` and `numArgs` to `SIZE(var)`.
!
! The routine parses every expression and selects the parser engine.
! It replaces any parser that `obj` already holds.
! At evaluation, `args(i)` is the value of `var(i)` in every expression.
!
! @note
! `numReturns` must not exceed `TypeUserFunctionOpt%maxVectorValue`.
! @endnote
!
! Examples
!
! - [test 5](|classes|UserFunction/examples/Vector/Initiate_test_5.F90)
! - [test 5](|classes|UserFunction/examples/GetVectorValue_test_5.F90)
!
! See also: [[obj_GetVectorValue_1]], [[obj_SetScalarEquationParser]]

INTERFACE
  MODULE SUBROUTINE obj_SetVectorEquationParser(obj, funcStr, var)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated vector function with matching input/output counts
    TYPE(String), INTENT(IN) :: funcStr(:)
    !! One expression per output component.
    !! `SIZE(funcStr)` must equal `obj%numReturns`.
    CHARACTER(LEN=*), DIMENSION(:), INTENT(IN) :: var
    !! Variable names, in the order of the evaluation `args`.
    !! `SIZE(var)` is the number of variables.
  END SUBROUTINE obj_SetVectorEquationParser
END INTERFACE

!----------------------------------------------------------------------------
!                                             SetMatrixConstantVal@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Store a constant matrix and select constant evaluation
!
! Stores a constant matrix and selects the constant engine.
! The routine copies the leading block of `val` with the size
! `obj%returnShape`.
!
! Initiate `obj` with a matrix return type and a `returnShape` first.
!
! @note
! Each entry of `returnShape` must not exceed
! `TypeUserFunctionOpt%maxMatrixValue`.
! @endnote
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetMatrixConstantVal_test_1.F90)
!
! See also: [[obj_GetMatrixValue_1]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetMatrixConstantVal(obj, val)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated matrix function with a configured `returnShape`
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! Constant matrix.
    !! The routine copies its leading block of size `obj%returnShape`.
  END SUBROUTINE obj_SetMatrixConstantVal
END INTERFACE

!----------------------------------------------------------------------------
!                                        SetMatrixFunctionPointer@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select an external matrix Fortran callback
!
! Makes the function call an external matrix Fortran procedure.
! The routine marks the function as external and selects the external
! engine.
!
! Initiate `obj` with a matrix return type first. The procedure must
! match `InterfaceMatrixSubroutine`. The routine stores the pointer. It
! does not copy the procedure.
!
! The procedure writes the matrix to `ans` and sets `nrow` and `ncol`.
! These must agree with `returnShape` of `obj`.
!
! @warning
! The target of `func` must stay valid for as long as `obj` uses it.
! @endwarning
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetMatrixFunctionPointer_test_1.F90)
!
! See also: [[obj_GetMatrixValue_1]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetMatrixFunctionPointer(obj, func)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated matrix function
    PROCEDURE(InterfaceMatrixSubroutine), POINTER, INTENT(IN) :: func
    !! Associated pointer to the matrix procedure
  END SUBROUTINE obj_SetMatrixFunctionPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                         SetMatrixEquationParser@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-01-16
! summary: Select a parsed expression for each matrix entry
!
! Makes the function evaluate one math expression for each matrix entry.
! The entry `(i, j)` of the result comes from `funcStr(i, j)`.
!
! Initiate `obj` with a matrix return type first.
! Set `returnShape` to `SHAPE(funcStr)` and `numArgs` to `SIZE(var)`.
!
! The routine parses every expression in the `returnShape` block.
! It replaces any parser that `obj` already holds.
! At evaluation, `args(i)` is the value of `var(i)` in every expression.
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/SetMatrixEquationParser_test_1.F90)
!
! See also: [[obj_GetMatrixValue_1]], [[obj_SetVectorEquationParser]]

INTERFACE
  MODULE SUBROUTINE obj_SetMatrixEquationParser(obj, funcStr, var)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Initiated matrix function with matching shape and input count
    TYPE(String), INTENT(IN) :: funcStr(:, :)
    !! One expression per matrix entry.
    !! `SHAPE(funcStr)` must equal `obj%returnShape`.
    CHARACTER(LEN=*), DIMENSION(:), INTENT(IN) :: var
    !! Variable names, in the order of the evaluation `args`.
    !! `SIZE(var)` is the number of variables.
  END SUBROUTINE obj_SetMatrixEquationParser
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetScalarValue_Lua1@ScalarLuaMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Evaluate a scalar Lua function once
!
! Calls the Lua function of `obj` with one set of arguments.
! It stores the single number the function returns in `val`.
!
! The routine opens the Lua state on the first call and keeps it open.
! Set the script and function name with [[obj_SetLuaScript]] first.
!
! This is an internal routine of [[obj_GetScalarValue_1]].
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Scalar/GetScalarValue_test_1.F90)
! - [test 3](|classes|UserFunction/examples/Scalar/GetScalarValue_test_3.F90)
! - [test 4](|classes|UserFunction/examples/Scalar/GetScalarValue_test_4.F90)
!
! See also: [[obj_GetScalarValue_1]], [[GetScalarValue_Lua2]]
INTERFACE
  MODULE SUBROUTINE GetScalarValue_Lua1(obj, val, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Scalar function that uses a Lua script
    REAL(DFP), INTENT(INOUT) :: val
    !! Value returned by the Lua function
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Arguments of the function.
    !! `SIZE(args)` must be at least `obj%numArgs`.
    !! The routine passes the first `obj%numArgs` entries to Lua.
  END SUBROUTINE GetScalarValue_Lua1
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetScalarValue_Lua2@ScalarLuaMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Evaluate a scalar Lua function for many argument sets
!
! Calls the Lua function of `obj` once for each of the first `tsize`
! columns of `args`. It stores the result of column `i` in `val(i)`.
!
! The routine opens the Lua state on the first call and keeps it open.
! Set the script and function name with [[obj_SetLuaScript]] first.
!
! This is an internal routine of [[obj_GetScalarValue_2]].
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Scalar/GetScalarValue_test_2.F90)
! - [test 4](|classes|UserFunction/examples/Scalar/GetScalarValue_test_4.F90)
!
! See also: [[obj_GetScalarValue_2]], [[GetScalarValue_Lua1]]
INTERFACE
  MODULE SUBROUTINE GetScalarValue_Lua2(obj, val, tsize, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Scalar function that uses a Lua script
    REAL(DFP), INTENT(INOUT) :: val(:)
    !! `val(i)` is the value at `args(:, i)`.
    !! `SIZE(val)` must be at least `tsize`.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of values to compute, that is, the number of columns of
    !! `args` to use
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:, :)
    !! Each column is one set of arguments.
    !! The number of rows must be at least `obj%numArgs`.
    !! The number of columns must be at least `tsize`.
  END SUBROUTINE GetScalarValue_Lua2
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetVectorValue_Lua1@VectorLuaMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Evaluate a vector Lua function once
!
! Calls the Lua function of `obj` with one set of arguments.
! The function returns `obj%numReturns` numbers.
! The routine stores them in the first entries of `val`.
!
! The routine opens the Lua state on the first call and keeps it open.
! Set the script and function name with [[obj_SetLuaScript]] first.
!
! @note
! The routine does not use `tsize`. It always writes `obj%numReturns`
! values.
! @endnote
!
! This is an internal routine of [[obj_GetVectorValue_1]].
!
! Examples
!
! - [test 1](|classes|UserFunction/examples/Vector/GetVectorValue_test_1.F90)
! - [test 3](|classes|UserFunction/examples/Vector/GetVectorValue_test_3.F90)
!
! See also: [[obj_GetVectorValue_1]], [[GetVectorValue_Lua2]]
INTERFACE
  MODULE SUBROUTINE GetVectorValue_Lua1(obj, val, tsize, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Vector function that uses a Lua script
    REAL(DFP), INTENT(INOUT) :: val(:)
    !! Returned values.
    !! `SIZE(val)` must be at least `obj%numReturns`.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Number of values in `val`. The routine does not use it.
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:)
    !! Arguments of the function.
    !! `SIZE(args)` must be at least `obj%numArgs`.
  END SUBROUTINE GetVectorValue_Lua1
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetVectorValue_Lua2@VectorLuaMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Evaluate a vector Lua function for many argument sets
!
! Calls the Lua function of `obj` once for each of the first `ncol`
! columns of `args`. It stores the `obj%numReturns` results of column
! `i` in `val(1:obj%numReturns, i)`.
!
! The routine opens the Lua state on the first call and keeps it open.
! Set the script and function name with [[obj_SetLuaScript]] first.
!
! This is an internal routine of [[obj_GetVectorValue_2]].
!
! Examples
!
! - [test 2](|classes|UserFunction/examples/Vector/GetVectorValue_test_2.F90)
! - [test 4](|classes|UserFunction/examples/Vector/GetVectorValue_test_4.F90)
!
! See also: [[obj_GetVectorValue_2]], [[GetVectorValue_Lua1]]
INTERFACE
  MODULE SUBROUTINE GetVectorValue_Lua2(obj, val, ncol, args)
    CLASS(UserFunction_), INTENT(INOUT) :: obj
    !! Vector function that uses a Lua script
    REAL(DFP), INTENT(INOUT) :: val(:, :)
    !! `val(:, i)` is the value at `args(:, i)`.
    !! The number of rows must be at least `obj%numReturns`.
    !! The number of columns must be at least `ncol`.
    INTEGER(I4B), INTENT(IN) :: ncol
    !! Number of columns of `args` and `val` to use
    REAL(DFP), INTENT(IN), OPTIONAL :: args(:, :)
    !! Each column is one set of arguments.
    !! The number of rows must be at least `obj%numArgs`.
    !! The number of columns must be at least `ncol`.
  END SUBROUTINE GetVectorValue_Lua2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UserFunction_Class
