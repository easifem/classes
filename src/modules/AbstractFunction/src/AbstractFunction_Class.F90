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
!

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract types for functions of one, two, three or N variables
!
! This module defines the parent type `AbstractFunction_` and four
! children, one for each number of variables.
!
! - `AbstractFunction1D_` for a function of one variable.
! - `AbstractFunction2D_` for a function of two variables.
! - `AbstractFunction3D_` for a function of three variables.
! - `AbstractFunctionND_` for a function of any number of variables.
!
! Each child stores the names of its variables in `varname`.
! A concrete type extends one child and supplies `EvalScalar` (`Eval` for
! `AbstractFunctionND_`) and `EvalGradient`.
!
! Each type has a pointer wrapper, for example
! `AbstractFunctionPointer1D_`. It holds one pointer `ptr` to a function.
! Use an array of wrappers to store pointers to several functions.
!
! Changes:
!   - 2026-12-15: The pointer wrappers are no longer `ABSTRACT`

MODULE AbstractFunction_Class
USE String_Class, ONLY: String
USE GlobalData
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                  AbstractFunction_Class
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Parent type of all abstract functions
!
! This type has no components.
! It gives the other function types a common parent.
! Use one of its children, such as [[AbstractFunction1D_]].

TYPE, ABSTRACT :: AbstractFunction_
CONTAINS
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate
  !! Clears the object, see [[func_Deallocate]]
END TYPE AbstractFunction_

PUBLIC :: AbstractFunction_

!----------------------------------------------------------------------------
!                                                  AbstractFunctionPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractFunction_]]
!
! This type holds one pointer to an [[AbstractFunction_]].
! The pointer is null until you associate it with a function.
!
! Changes:
!   - 2026-12-15: The type is no longer `ABSTRACT`
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/AbstractFunctionPointer_test_1.F90)

TYPE :: AbstractFunctionPointer_
  CLASS(AbstractFunction_), POINTER :: ptr => NULL()
  !! pointer to the function, null by default
END TYPE AbstractFunctionPointer_

PUBLIC :: AbstractFunctionPointer_

!----------------------------------------------------------------------------
!                                                  AbstractFunction_Class
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract function of one variable
!
! A child of this type must supply `EvalScalar` and `EvalGradient`.
! `EvalScalar` returns the value at a point.
! `EvalGradient` returns the derivative at a point.
! The generic name `Eval` calls `EvalScalar`.
!
! The component `varname` holds the name of the variable.

TYPE, ABSTRACT, EXTENDS(AbstractFunction_) :: AbstractFunction1D_
  TYPE(String) :: varname
  !! name of the variable
CONTAINS
  PRIVATE
  PROCEDURE(func_EvalScalar1), DEFERRED, PUBLIC, PASS(Obj) :: EvalScalar
  !! Value of the function at a point, see `func_evalscalar1`
  GENERIC, PUBLIC :: Eval => EvalScalar !!, EvalVector
  !! Generic name of `EvalScalar`
  PROCEDURE(func_EvalGradient1), DEFERRED, PUBLIC, PASS(Obj) :: &
    & EvalGradient
  !! Derivative of the function at a point, see `func_EvalGradient1`
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate1
  !! Clears `varname`, see [[func_Deallocate1]]
  PROCEDURE, PUBLIC, PASS(obj) :: GetVarName => func_GetVarName1
  !! Returns `varname`, see [[func_GetVarName1]]
END TYPE AbstractFunction1D_

PUBLIC :: AbstractFunction1D_

!----------------------------------------------------------------------------
!                                                  AbstractFunctionPointer1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractFunction1D_]]
!
! This type holds one pointer to an [[AbstractFunction1D_]].
! The pointer is null until you associate it with a function.
!
! Changes:
!   - 2026-12-15: The type is no longer `ABSTRACT`
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/AbstractFunctionPointer_test_1.F90)

TYPE :: AbstractFunctionPointer1D_
  CLASS(AbstractFunction1D_), POINTER :: ptr => NULL()
  !! pointer to the function, null by default
END TYPE AbstractFunctionPointer1D_

PUBLIC :: AbstractFunctionPointer1D_

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the scalar evaluation of a one-variable function
!
! This is the interface that a child of [[AbstractFunction1D_]] follows
! to evaluate the function at one point.
! The function returns the value of the function at `x`.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `x`

ABSTRACT INTERFACE
  RECURSIVE PURE FUNCTION func_evalscalar1(obj, x) RESULT(ans)
    IMPORT AbstractFunction1D_, DFP
    CLASS(AbstractFunction1D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x
    !! the evaluation point
    REAL(DFP) :: ans
    !! value of the function at `x`
  END FUNCTION func_evalscalar1
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the vector evaluation of a one-variable function
!
! This is the interface that a child of [[AbstractFunction1D_]] follows
! to evaluate the function at several points.
! The function returns one value for each entry of `x`.
!
! Returns:
!   ans : REAL(DFP) - values of the function, `SIZE(ans) = SIZE(x)`

ABSTRACT INTERFACE
  RECURSIVE PURE FUNCTION func_evalvector1(obj, x) RESULT(ans)
    IMPORT AbstractFunction1D_, DFP
    CLASS(AbstractFunction1D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x(:)
    !! the evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! value of the function at each point, same size as `x`
  END FUNCTION func_evalvector1
END INTERFACE

!----------------------------------------------------------------------------
!                                                              EvalGradient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the gradient of a one-variable function
!
! This is the interface that a child of [[AbstractFunction1D_]] follows
! to evaluate the derivative of the function at one point.
!
! Returns:
!   ans : REAL(DFP) - derivative of the function at `x`

ABSTRACT INTERFACE
  RECURSIVE PURE FUNCTION func_EvalGradient1(obj, x) RESULT(ans)
    IMPORT AbstractFunction1D_, DFP
    CLASS(AbstractFunction1D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x
    !! the evaluation point
    REAL(DFP) :: ans
    !! derivative of the function at `x`
  END FUNCTION func_EvalGradient1
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Deallocate the data of a one-variable function
!
! Clears the variable name `varname` of `obj`.
! The name becomes an empty string.
! Calling it on an object without a name is safe.
!
! The generic name `AbstractFunction1DDeallocate` calls the same routine.
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/Deallocate_test_1.F90)
!
! See also: [[func_Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate1(obj)
    CLASS(AbstractFunction1D_), INTENT(INOUT) :: obj
    !! one-variable function to clear
  END SUBROUTINE func_Deallocate1
END INTERFACE

INTERFACE AbstractFunction1DDeallocate
  MODULE PROCEDURE func_Deallocate1
END INTERFACE AbstractFunction1DDeallocate

PUBLIC :: AbstractFunction1DDeallocate

!----------------------------------------------------------------------------
!                                                         GetVarName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-08
! summary: Returns the name of the variable of a one-variable function
!
! Returns a copy of `obj%varname`.
! The result is empty if the name was never set or `obj` was deallocated.
!
! Returns:
!   ans : TYPE(String) - name of the variable
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/GetVarName_test_1.F90)
!
! See also: [[func_Deallocate1]]

INTERFACE
  MODULE PURE FUNCTION func_GetVarname1(obj) RESULT(ans)
    CLASS(AbstractFunction1D_), INTENT(IN) :: obj
    !! one-variable function
    TYPE(String) :: ans
    !! name of the variable
  END FUNCTION func_GetVarname1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       AbstractFunction2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract function of two variables
!
! A child of this type must supply `EvalScalar` and `EvalGradient`.
! `EvalScalar` returns the value at a point `(x, y)`.
! `EvalGradient` returns one partial derivative at that point.
! The generic name `Eval` calls `EvalScalar`.
!
! The component `varname` holds the names of the two variables.

TYPE, ABSTRACT, EXTENDS(AbstractFunction_) :: AbstractFunction2D_
  TYPE(String) :: varname(2)
  !! names of the two variables
CONTAINS
  PRIVATE
  PROCEDURE(func_Eval2), DEFERRED, PUBLIC, PASS(Obj) :: EvalScalar
  !! Value of the function at a point, see `func_Eval2`
  GENERIC, PUBLIC :: Eval => EvalScalar !!, EvalVector
  !! Generic name of `EvalScalar`
  PROCEDURE(func_EvalGradient2), DEFERRED, PUBLIC, PASS(Obj) :: &
    & EvalGradient
  !! Partial derivative of the function, see `func_EvalGradient2`
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate2
  !! Clears `varname`, see [[func_Deallocate2]]
  PROCEDURE, PUBLIC, PASS(obj) :: GetVarName => func_GetVarName2
  !! Returns `varname`
END TYPE AbstractFunction2D_

PUBLIC :: AbstractFunction2D_

!----------------------------------------------------------------------------
!                                                  AbstractFunctionPointer2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractFunction2D_]]
!
! This type holds one pointer to an [[AbstractFunction2D_]].
! The pointer is null until you associate it with a function.
!
! Changes:
!   - 2026-12-15: The type is no longer `ABSTRACT`
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/AbstractFunctionPointer_test_1.F90)

TYPE :: AbstractFunctionPointer2D_
  CLASS(AbstractFunction2D_), POINTER :: ptr => NULL()
  !! pointer to the function, null by default
END TYPE AbstractFunctionPointer2D_

PUBLIC :: AbstractFunctionPointer2D_

!----------------------------------------------------------------------------
!                                                       AbstractFunction3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract function of three variables
!
! A child of this type must supply `EvalScalar` and `EvalGradient`.
! `EvalScalar` returns the value at a point `(x, y, z)`.
! `EvalGradient` returns one partial derivative at that point.
! The generic name `Eval` calls `EvalScalar`.
!
! The component `varname` holds the names of the three variables.

TYPE, ABSTRACT, EXTENDS(AbstractFunction_) :: AbstractFunction3D_
  TYPE(String) :: varname(3)
  !! names of the three variables
CONTAINS
  PRIVATE
  PROCEDURE(func_Eval3), DEFERRED, PUBLIC, PASS(Obj) :: EvalScalar
  !! Value of the function at a point, see `func_Eval3`
  GENERIC, PUBLIC :: Eval => EvalScalar
  !! Generic name of `EvalScalar`
  PROCEDURE(func_EvalGradient3), DEFERRED, PUBLIC, PASS(Obj) :: &
    & EvalGradient
  !! Partial derivative of the function, see `func_EvalGradient3`
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_Deallocate3
  !! Clears `varname`, see [[func_Deallocate3]]
  PROCEDURE, PUBLIC, PASS(obj) :: GetVarName => func_GetVarName3
  !! Returns `varname`
END TYPE AbstractFunction3D_

PUBLIC :: AbstractFunction3D_

!----------------------------------------------------------------------------
!                                                  AbstractFunctionPointer3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractFunction3D_]]
!
! This type holds one pointer to an [[AbstractFunction3D_]].
! The pointer is null until you associate it with a function.
!
! Changes:
!   - 2026-12-15: The type is no longer `ABSTRACT`
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/AbstractFunctionPointer_test_1.F90)

TYPE :: AbstractFunctionPointer3D_
  CLASS(AbstractFunction3D_), POINTER :: ptr => NULL()
  !! pointer to the function, null by default
END TYPE AbstractFunctionPointer3D_

PUBLIC :: AbstractFunctionPointer3D_

!----------------------------------------------------------------------------
!                                                       AbstractFunctionND_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Abstract function of N variables
!
! A child of this type must supply `Eval` and `EvalGradient`.
! `Eval` returns the value at a point `x`, an array with one entry per
! variable.
! `EvalGradient` returns one partial derivative at that point.
!
! The component `varname` holds the names of the variables.
! It is not allocated until the child sets it.

TYPE, ABSTRACT, EXTENDS(AbstractFunction_) :: AbstractFunctionND_
  TYPE(String), ALLOCATABLE :: varname(:)
  !! names of the variables, one per variable
CONTAINS
  PRIVATE
  PROCEDURE(func_EvalN), DEFERRED, PUBLIC, PASS(Obj) :: Eval
  !! Value of the function at a point, see `func_EvalN`
  PROCEDURE(func_EvalGradientN), DEFERRED, PUBLIC, PASS(Obj) :: &
    & EvalGradient
  !! Partial derivative of the function, see `func_EvalGradientN`
  PROCEDURE, PUBLIC, PASS(Obj) :: DEALLOCATE => func_DeallocateN
  !! Frees `varname`, see [[func_DeallocateN]]
  PROCEDURE, PUBLIC, PASS(obj) :: GetVarName => func_GetVarNameN
  !! Returns `varname`
END TYPE AbstractFunctionND_

PUBLIC :: AbstractFunctionND_

!----------------------------------------------------------------------------
!                                                  AbstractFunctionPointerND_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper for [[AbstractFunctionND_]]
!
! This type holds one pointer to an [[AbstractFunctionND_]].
! The pointer is null until you associate it with a function.
!
! Changes:
!   - 2026-12-15: The type is no longer `ABSTRACT`
!
! Examples
!
! - [test 1](|classes|AbstractFunction/examples/AbstractFunctionPointer_test_1.F90)

TYPE :: AbstractFunctionPointerND_
  CLASS(AbstractFunctionND_), POINTER :: ptr => NULL()
  !! pointer to the function, null by default
END TYPE AbstractFunctionPointerND_

PUBLIC :: AbstractFunctionPointerND_

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the evaluation of a two-variable function
!
! This is the interface that a child of [[AbstractFunction2D_]] follows
! to evaluate the function at the point `(x, y)`.
! The function is elemental, so `x` and `y` can be arrays of the same
! shape.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `(x, y)`

ABSTRACT INTERFACE
  ELEMENTAL FUNCTION func_eval2(obj, x, y) RESULT(ans)
    IMPORT AbstractFunction2D_, DFP
    CLASS(AbstractFunction2D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate of the point
    REAL(DFP) :: ans
    !! value of the function at `(x, y)`
  END FUNCTION func_eval2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the evaluation of a three-variable function
!
! This is the interface that a child of [[AbstractFunction3D_]] follows
! to evaluate the function at the point `(x, y, z)`.
! The function is elemental, so the coordinates can be arrays of the
! same shape.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `(x, y, z)`

ABSTRACT INTERFACE
  ELEMENTAL FUNCTION func_eval3(obj, x, y, z) RESULT(ans)
    IMPORT AbstractFunction3D_, DFP
    CLASS(AbstractFunction3D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate of the point
    REAL(DFP), INTENT(IN) :: z
    !! third coordinate of the point
    REAL(DFP) :: ans
    !! value of the function at `(x, y, z)`
  END FUNCTION func_eval3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the evaluation of an N-variable function
!
! This is the interface that a child of [[AbstractFunctionND_]] follows
! to evaluate the function at one point.
! The point is an array with one entry per variable.
!
! Returns:
!   ans : REAL(DFP) - value of the function at `x`

ABSTRACT INTERFACE
  PURE FUNCTION func_evalN(obj, x) RESULT(ans)
    IMPORT AbstractFunctionND_, DFP
    CLASS(AbstractFunctionND_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x(:)
    !! coordinates of the point, one entry per variable
    REAL(DFP) :: ans
    !! value of the function at `x`
  END FUNCTION func_evalN
END INTERFACE

!----------------------------------------------------------------------------
!                                                              EvalGradient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the gradient of a two-variable function
!
! This is the interface that a child of [[AbstractFunction2D_]] follows
! to evaluate one component of the gradient at the point `(x, y)`.
! The argument `dim` selects the component.
! The function is elemental, so `x` and `y` can be arrays of the same
! shape.
!
! Returns:
!   ans : REAL(DFP) - partial derivative along `dim` at `(x, y)`

ABSTRACT INTERFACE
  ELEMENTAL FUNCTION func_EvalGradient2(obj, x, y, dim) RESULT(ans)
    IMPORT AbstractFunction2D_, DFP, I4B
    CLASS(AbstractFunction2D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate of the point
    INTEGER(I4B), INTENT(IN) :: dim
    !! the variable to differentiate with, 1 for `x` and 2 for `y`
    REAL(DFP) :: ans
    !! partial derivative along `dim` at `(x, y)`
  END FUNCTION func_EvalGradient2
END INTERFACE

!----------------------------------------------------------------------------
!                                                              EvalGradient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the gradient of a three-variable function
!
! This is the interface that a child of [[AbstractFunction3D_]] follows
! to evaluate one component of the gradient at the point `(x, y, z)`.
! The argument `dim` selects the component.
! The function is elemental, so the coordinates can be arrays of the
! same shape.
!
! Returns:
!   ans : REAL(DFP) - partial derivative along `dim` at `(x, y, z)`

ABSTRACT INTERFACE
  ELEMENTAL FUNCTION func_EvalGradient3(obj, x, y, z, dim)  &
    & RESULT(ans)
    IMPORT AbstractFunction3D_, DFP, I4B
    CLASS(AbstractFunction3D_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate of the point
    REAL(DFP), INTENT(IN) :: z
    !! third coordinate of the point
    INTEGER(I4B), INTENT(IN) :: dim
    !! the variable to differentiate with, 1, 2 or 3 for `x`, `y` or `z`
    REAL(DFP) :: ans
    !! partial derivative along `dim` at `(x, y, z)`
  END FUNCTION func_EvalGradient3
END INTERFACE

!----------------------------------------------------------------------------
!                                                              EvalGradient
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Interface of the gradient of an N-variable function
!
! This is the interface that a child of [[AbstractFunctionND_]] follows
! to evaluate one component of the gradient at one point.
! The argument `dim` selects the component.
!
! Returns:
!   ans : REAL(DFP) - partial derivative along `dim` at `x`

ABSTRACT INTERFACE
  PURE FUNCTION func_EvalGradientN(obj, x, dim) RESULT(ans)
    IMPORT AbstractFunctionND_, DFP, I4B
    CLASS(AbstractFunctionND_), INTENT(IN) :: obj
    !! the function object
    REAL(DFP), INTENT(IN) :: x(:)
    !! coordinates of the point, one entry per variable
    INTEGER(I4B), INTENT(IN) :: dim
    !! index of the variable to differentiate with, from 1 to `SIZE(x)`
    REAL(DFP) :: ans
    !! partial derivative along `dim` at `x`
  END FUNCTION func_EvalGradientN
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Deallocate the data of an abstract function
!
! Does nothing for now, because `AbstractFunction_` has no data.
! The `Deallocate` routines of the child types call it first.
!
! The generic name `AbstractFunctionDeallocate` calls the same routine.
!
! Examples
!
! - [test 5](|classes|AbstractFunction/examples/Deallocate_test_5.F90)
!
! See also: [[func_Deallocate1]], [[func_Deallocate2]],
! [[func_Deallocate3]], [[func_DeallocateN]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(AbstractFunction_), INTENT(INOUT) :: obj
    !! function to clear
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE AbstractFunctionDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE AbstractFunctionDeallocate

PUBLIC :: AbstractFunctionDeallocate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Deallocate the data of a two-variable function
!
! Clears both variable names `obj%varname(1)` and `obj%varname(2)`.
! The names become empty strings.
!
! The generic name `AbstractFunction2DDeallocate` calls the same routine.
!
! Examples
!
! - [test 2](|classes|AbstractFunction/examples/Deallocate_test_2.F90)
!
! See also: [[func_Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate2(obj)
    CLASS(AbstractFunction2D_), INTENT(INOUT) :: obj
    !! two-variable function to clear
  END SUBROUTINE func_Deallocate2
END INTERFACE

INTERFACE AbstractFunction2DDeallocate
  MODULE PROCEDURE func_Deallocate2
END INTERFACE AbstractFunction2DDeallocate

PUBLIC :: AbstractFunction2DDeallocate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Deallocate the data of a three-variable function
!
! Clears the three variable names `obj%varname(1:3)`.
! The names become empty strings.
!
! The generic name `AbstractFunction3DDeallocate` calls the same routine.
!
! Examples
!
! - [test 3](|classes|AbstractFunction/examples/Deallocate_test_3.F90)
!
! See also: [[func_Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Deallocate3(obj)
    CLASS(AbstractFunction3D_), INTENT(INOUT) :: obj
    !! three-variable function to clear
  END SUBROUTINE func_Deallocate3
END INTERFACE

INTERFACE AbstractFunction3DDeallocate
  MODULE PROCEDURE func_Deallocate3
END INTERFACE AbstractFunction3DDeallocate

PUBLIC :: AbstractFunction3DDeallocate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Deallocate the data of an N-variable function
!
! Frees the array of variable names `obj%varname`.
! Calling it when `varname` is not allocated is safe.
!
! The generic name `AbstractFunctionNDDeallocate` calls the same routine.
!
! Examples
!
! - [test 4](|classes|AbstractFunction/examples/Deallocate_test_4.F90)
!
! See also: [[func_Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_DeallocateN(obj)
    CLASS(AbstractFunctionND_), INTENT(INOUT) :: obj
    !! N-variable function to clear
  END SUBROUTINE func_DeallocateN
END INTERFACE

INTERFACE AbstractFunctionNDDeallocate
  MODULE PROCEDURE func_DeallocateN
END INTERFACE AbstractFunctionNDDeallocate

PUBLIC :: AbstractFunctionNDDeallocate

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the names of the variables of a two-variable function
!
! Returns a copy of `obj%varname`.
! The names are in the order of the function arguments.
! A name is empty if it was never set or `obj` was deallocated.
!
! Returns:
!   ans : TYPE(String) - names of the two variables, SIZE(ans) = 2
!
! Examples
!
! - [test 2](|classes|AbstractFunction/examples/GetVarName_test_2.F90)
!
! See also: [[func_Deallocate2]]

INTERFACE
  MODULE PURE FUNCTION func_GetVarname2(obj) RESULT(ans)
    CLASS(AbstractFunction2D_), INTENT(IN) :: obj
    !! two-variable function
    TYPE(String) :: ans(2)
    !! names of the two variables
  END FUNCTION func_GetVarname2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the names of the variables of a three-variable function
!
! Returns a copy of `obj%varname`.
! The names are in the order of the function arguments.
! A name is empty if it was never set or `obj` was deallocated.
!
! Returns:
!   ans : TYPE(String) - names of the three variables, SIZE(ans) = 3
!
! Examples
!
! - [test 3](|classes|AbstractFunction/examples/GetVarName_test_3.F90)
!
! See also: [[func_Deallocate3]]

INTERFACE
  MODULE PURE FUNCTION func_GetVarname3(obj) RESULT(ans)
    CLASS(AbstractFunction3D_), INTENT(IN) :: obj
    !! three-variable function
    TYPE(String) :: ans(3)
    !! names of the three variables
  END FUNCTION func_GetVarname3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 GetVarName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the names of the variables of an N-variable function
!
! Returns a copy of `obj%varname`.
! The names are in the order of the function arguments.
! If `obj%varname` is not allocated, the result has size zero.
!
! Returns:
!   ans : TYPE(String) - names of the variables, allocatable
!
! Examples
!
! - [test 4](|classes|AbstractFunction/examples/GetVarName_test_4.F90)
!
! See also: [[func_DeallocateN]]

INTERFACE
  MODULE PURE FUNCTION func_GetVarnameN(obj) RESULT(ans)
    CLASS(AbstractFunctionND_), INTENT(IN) :: obj
    !! N-variable function
    TYPE(String), ALLOCATABLE :: ans(:)
    !! names of the variables
  END FUNCTION func_GetVarnameN
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractFunction_Class
