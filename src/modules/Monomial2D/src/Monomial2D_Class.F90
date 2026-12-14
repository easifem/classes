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

MODULE Monomial2D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractFunction_Class
USE AbstractBasis_Class
USE Monomial1D_Class
IMPLICIT NONE
PRIVATE
CHARACTER(LEN=*), PARAMETER :: modName = "Monomial2D_Class"

!----------------------------------------------------------------------------
!                                                                Monomial2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Monomial of two variables, $x^{n1} y^{n2}$
!
! `Monomial2D_` stores one monomial $x^{n1} y^{n2}$ with coefficient 1.
! It extends `AbstractBasis2D_`, so it is a function of two variables.
! The parent type keeps the variable names and the unique id.
!
! A new object has both powers equal to -1.
! Call `Initiate` to set the powers and names.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomial2D_test_1.F90)
!
! See also: [[Monomial2DPointer_]]

TYPE, EXTENDS(AbstractBasis2D_) :: Monomial2D_
  PRIVATE
  INTEGER(I4B) :: n1 = -1_I4B
    !! power of the first variable, -1 until initiated
  INTEGER(I4B) :: n2 = -1_I4B
    !! power of the second variable, -1 until initiated
CONTAINS
    !!
    !! @ConstructorMethods
    !!
  PROCEDURE, PASS(obj) :: Initiate1 => func_Initiate1
    !! Initiates from two powers and two names
  PROCEDURE, PASS(obj) :: Initiate2 => func_Initiate2
    !! Initiates from two 1D monomials
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2
    !! Generic name for the initiate methods
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => func_Deallocate
    !! Resets the monomial to its empty state
  FINAL :: func_Final
    !! Finalizer
    !!
    !! @GetMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => func_Eval
    !! Evaluates the monomial at a point
  PROCEDURE, PUBLIC, PASS(obj) :: EvalGradient => func_EvalGradient
    !! Evaluates one partial derivative at a point
  PROCEDURE, PUBLIC, PASS(obj) :: Grad => func_Grad
    !! Returns the monomial with one power lowered by one
  GENERIC, PUBLIC :: OPERATOR(.Grad.) => Grad
    !! Operator form of `Grad`
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForUID => &
    & func_GetStringForUID
    !! Returns the string that identifies the monomial
  PROCEDURE, PUBLIC, PASS(obj) :: GetDisplayString =>  &
    & func_GetDisplayString
    !! Returns the monomial as a string for printing
  PROCEDURE, PUBLIC, PASS(obj) :: GetDegree => func_GetDegree
    !! Returns the powers of the two variables
  PROCEDURE, PUBLIC, PASS(obj) :: GetCoeff => func_GetCoeff
    !! Returns the coefficient, always 1
    !!
    !! @DisplayMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
    !! Prints the monomial with a message
    !!
    !! @OperatorMethods
    !!
    !! OPERATOR(*)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjObj => &
    & func_Multiplication_obj_obj
    !! Returns the product of two monomials
  GENERIC, PUBLIC :: OPERATOR(*) => MultiplicationObjObj
    !! Operator form of the product
    !!
    !! @AssignmentMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjObj => func_AssignObjObj
    !! Copies one monomial into another
  GENERIC, PUBLIC :: ASSIGNMENT(=) => AssignObjObj
    !! Assignment operator
    !!
    !! @BasisMethods
    !!
END TYPE Monomial2D_

PUBLIC :: Monomial2D_

!----------------------------------------------------------------------------
!                                                         Monomial2DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to a `Monomial2D_`
!
! Use this type to build arrays of pointers to monomials.
! The pointer `ptr` is not associated by default.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomial2D_Pointer_test_1.F90)
!
! See also: [[Monomial2D_]]

TYPE :: Monomial2DPointer_
  CLASS(Monomial2D_), POINTER :: ptr => NULL()
    !! pointer to a monomial
END TYPE Monomial2DPointer_

PUBLIC :: Monomial2DPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Initiates a 2D monomial from two powers and two names
!
! Initiates `obj` as the monomial $x^{n1} y^{n2}$.
! The names `varname1` and `varname2` label the two variables.
! The routine also sets the unique id of `obj` from its powers and names.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Initiate_test_1.F90)
!
! See also: [[func_Initiate2]]

INTERFACE
  MODULE ELEMENTAL SUBROUTINE func_Initiate1(obj, n1, n2, varname1, varname2)
    CLASS(Monomial2D_), INTENT(INOUT) :: obj
    !! monomial to initiate, $x^{n1} y^{n2}$
    INTEGER(I4B), INTENT(IN) :: n1
    !! power of variable 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! power of variable 2
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! varname of variable 1
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! varname of variable 2
  END SUBROUTINE func_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                             Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Initiates a 2D monomial as the product of two 1D monomials
!
! Initiates `obj` as `f1 * f2`.
! The powers and variable names come from `f1` and `f2`.
! The monomial `f1` gives the first variable and `f2` the second.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Initiate_test_1.F90)
!
! See also: [[func_Initiate1]]

INTERFACE
  MODULE ELEMENTAL SUBROUTINE func_Initiate2(obj, f1, f2)
    CLASS(Monomial2D_), INTENT(INOUT) :: obj
    !! monomial to initiate, `f1 * f2`
    CLASS(Monomial1D_), INTENT(IN) :: f1
    !! monomial for first variable
    CLASS(Monomial1D_), INTENT(IN) :: f2
    !! monomial for second variable
  END SUBROUTINE func_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                             Monomial2D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the 2D monomial from two powers and two names
!
! Returns the monomial $x^{n1} y^{n2}$.
! The names `varname1` and `varname2` label the two variables.
! This is the function form of [[func_Initiate1]].
! It is available through the generic name `Monomial2D`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomial2D_test_1.F90)
!
! See also: [[func_Monomial2D2]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Monomial2D1(n1, n2, varname1, varname2) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! power of variable 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! power of variable 2
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! varname of variable 1
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! varname of variable 2
    TYPE(Monomial2D_) :: ans
    !! the monomial $x^{n1} y^{n2}$
  END FUNCTION func_Monomial2D1
END INTERFACE

INTERFACE Monomial2D
  MODULE PROCEDURE func_Monomial2D1
END INTERFACE Monomial2D

PUBLIC :: Monomial2D

!----------------------------------------------------------------------------
!                                             Monomial2D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the product of two 1D monomials as a 2D monomial
!
! Returns `f1 * f2`.
! The powers and variable names come from `f1` and `f2`.
! This is the function form of [[func_Initiate2]].
! It is available through the generic name `Monomial2D`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomial2D_test_1.F90)
!
! See also: [[func_Monomial2D1]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Monomial2D2(f1, f2) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: f1
    !! monomial for first variable
    CLASS(Monomial1D_), INTENT(IN) :: f2
    !! monomial for second variable
    TYPE(Monomial2D_) :: ans
    !! the monomial `f1 * f2`
  END FUNCTION func_Monomial2D2
END INTERFACE

INTERFACE Monomial2D
  MODULE PROCEDURE func_Monomial2D2
END INTERFACE Monomial2D

!----------------------------------------------------------------------------
!                                     Monomial2D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to a new 2D monomial from powers and names
!
! Allocates a new monomial $x^{n1} y^{n2}$ and returns a pointer to it.
! The names `varname1` and `varname2` label the two variables.
! The caller owns the pointer and must deallocate it.
! It is available through the generic name `Monomial2D_Pointer`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomial2D_Pointer_test_1.F90)
!
! See also: [[func_Monomial2D_Pointer2]]

INTERFACE
  MODULE FUNCTION func_Monomial2D_Pointer1(n1, n2, varname1, varname2) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! power of variable 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! power of variable 2
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! varname of variable 1
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! varname of variable 2
    CLASS(Monomial2D_), POINTER :: ans
    !! pointer to the new monomial $x^{n1} y^{n2}$
  END FUNCTION func_Monomial2D_Pointer1
END INTERFACE

INTERFACE Monomial2D_Pointer
  MODULE PROCEDURE func_Monomial2D_Pointer1
END INTERFACE Monomial2D_Pointer

PUBLIC :: Monomial2D_Pointer

!----------------------------------------------------------------------------
!                                      Monomial2D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns a pointer to a new product of two 1D monomials
!
! Allocates a new monomial `f1 * f2` and returns a pointer to it.
! The powers and variable names come from `f1` and `f2`.
! The caller owns the pointer and must deallocate it.
! It is available through the generic name `Monomial2D_Pointer`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomial2D_Pointer_test_1.F90)
!
! See also: [[func_Monomial2D_Pointer1]]

INTERFACE
  MODULE FUNCTION func_Monomial2D_Pointer2(f1, f2) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: f1
    !! monomial for first variable
    CLASS(Monomial1D_), INTENT(IN) :: f2
    !! monomial for second variable
    CLASS(Monomial2D_), POINTER :: ans
    !! pointer to the new monomial `f1 * f2`
  END FUNCTION func_Monomial2D_Pointer2
END INTERFACE

INTERFACE Monomial2D_Pointer
  MODULE PROCEDURE func_Monomial2D_Pointer2
END INTERFACE Monomial2D_Pointer

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Resets a 2D monomial to its empty state
!
! Sets both powers of `obj` to -1 and its unique id to 0.
! It also resets the data of the parent class.
! The generic name is `Monomial2DDeallocate`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(Monomial2D_), INTENT(INOUT) :: obj
    !! monomial to reset
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE Monomial2DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE Monomial2DDeallocate

PUBLIC :: Monomial2DDeallocate

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `Monomial2D_`
!
! Resets `obj` when the compiler destroys it.
! It does the same as the `Deallocate` method.
!
! See also: [[func_Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(Monomial2D_), INTENT(INOUT) :: obj
    !! monomial to finalize
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates the 2D monomial at a point
!
! Returns $x^{n1} y^{n2}$ at the point `(x, y)`.
! Here `n1` and `n2` are the powers of `obj`.
! The binding name is `EvalScalar`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/EvalScalar_test_1.F90)
!
! See also: [[func_EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_eval(obj, x, y) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x, y
    !! coordinates of the point
    REAL(DFP) :: ans
    !! value of the monomial at `(x, y)`
  END FUNCTION func_eval
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Evaluates one partial derivative of the monomial at a point
!
! Returns a partial derivative of $x^{n1} y^{n2}$ at `(x, y)`.
! If `dim` is 1, it returns $n1 \, x^{n1-1} y^{n2}$.
! For any other `dim`, it returns $n2 \, x^{n1} y^{n2-1}$.
!
! @note
! A power of 0 gives a derivative of 0 in that direction.
! @endnote
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/EvalGradient_test_1.F90)
!
! See also: [[func_eval]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_EvalGradient(obj, x, y, dim) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate of the point
    INTEGER(I4B), INTENT(IN) :: dim
    !! direction of the derivative, 1 for `x`, otherwise `y`
    REAL(DFP) :: ans
    !! value of the partial derivative at `(x, y)`
  END FUNCTION func_EvalGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Grad@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the monomial with one power lowered by one
!
! Returns a new monomial for the derivative direction `dim`.
! If `dim` is 1, the power of the first variable drops by one.
! For any other `dim`, the power of the second variable drops by one.
! A power never goes below 0.
!
! @note
! The factor from differentiation is not applied. The result has
! coefficient 1, as every `Monomial2D_` does.
! @endnote
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Grad_test_1.F90)
!
! See also: [[func_EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Grad(obj, dim) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    INTEGER(I4B), INTENT(IN) :: dim
    !! direction of the derivative, 1 for the first variable, otherwise
    !! the second
    TYPE(Monomial2D_) :: ans
    !! monomial with one power lowered, same variable names as `obj`
  END FUNCTION func_Grad
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the string that identifies the monomial
!
! Returns a string made of both variables and their powers.
! For powers 2 and 1 of `x` and `y`, the string is `x^2*y^1`.
! Both variables always appear, even when a power is 0.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/GetStringForUID_test_1.F90)
!
! See also: [[func_GetDisplayString]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetStringForUID(obj) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(String) :: ans
    !! identifying string, such as `x^2*y^1`
  END FUNCTION func_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetDisplayString@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the monomial as a string for printing
!
! Returns the variables with their powers, joined by a space.
! For powers 2 and 1 of `x` and `y`, the string is `x^2 y^1`.
! The string omits a variable with power 0.
! If both powers are 0, the string is empty.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/GetDisplayString_test_1.F90)
!
! See also: [[func_GetStringForUID]], [[func_Display]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetDisplayString(obj) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(String) :: ans
    !! string for printing, such as `x^2 y^1`
  END FUNCTION func_GetDisplayString
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDegree@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the powers of the two variables
!
! Returns the powers of the first and second variable.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/GetDegree_test_1.F90)
!
! See also: [[func_GetCoeff]]

INTERFACE
  MODULE PURE FUNCTION func_GetDegree(obj) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    INTEGER(I4B) :: ans(2)
    !! powers of the first and second variable
  END FUNCTION func_GetDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetCoeff@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the coefficient of the monomial
!
! Returns the coefficient of the monomial.
! It is always 1.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/GetCoeff_test_1.F90)
!
! See also: [[func_GetDegree]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetCoeff(obj) RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP) :: ans
    !! coefficient, always 1
  END FUNCTION func_GetCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Prints the monomial with a message
!
! Prints the message `msg`, then the monomial as given by
! [[func_GetDisplayString]].
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Display_test_1.F90)
!
! See also: [[func_GetDisplayString]]

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(Monomial2D_), INTENT(IN) :: obj
    !! the monomial
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the monomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; if absent, `Display` chooses the unit
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-14
! summary: Returns the product of two 2D monomials
!
! Returns the product of `obj1` and `obj2`.
! The powers of the product are the sums of the powers of the factors.
! The product takes its variable names from `obj1`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Multiplication_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Multiplication_obj_obj(obj1, obj2) &
    & RESULT(ans)
    CLASS(Monomial2D_), INTENT(IN) :: obj1
    !! first factor
    CLASS(Monomial2D_), INTENT(IN) :: obj2
    !! second factor
    TYPE(Monomial2D_) :: ans
    !! product of `obj1` and `obj2`
  END FUNCTION func_Multiplication_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies one 2D monomial into another
!
! Copies the powers, the identifier and the variable names of `obj2`
! into `obj`.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Assign_test_1.F90)
!
! See also: [[func_AssignObjVecObjVec]]

INTERFACE
  MODULE PURE SUBROUTINE func_AssignObjObj(obj, obj2)
    CLASS(Monomial2D_), INTENT(INOUT) :: obj
    !! the monomial that receives the copy
    CLASS(Monomial2D_), INTENT(IN) :: obj2
    !! the monomial to copy
  END SUBROUTINE func_AssignObjObj
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copies an array of 2D monomials into another array
!
! Copies `obj2` into `obj`, as in the assignment `obj = obj2`.
! The routine allocates `obj` when it is not allocated.
! It reallocates `obj` when its size differs from the size of `obj2`.
! Then it copies the monomials one by one.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Assign_test_1.F90)
!
! See also: [[func_AssignObjObj]]

INTERFACE
  MODULE PURE SUBROUTINE func_AssignObjVecObjVec(obj, obj2)
    CLASS(Monomial2D_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! the array that receives the copy, same size as `obj2` on return
    CLASS(Monomial2D_), INTENT(IN) :: obj2(:)
    !! the array to copy
  END SUBROUTINE func_AssignObjVecObjVec
END INTERFACE

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE func_AssignObjVecObjVec
END INTERFACE ASSIGNMENT(=)

PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                   Monomials2D@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-13
! summary: Returns the monomial basis of a Lagrange polynomial space
!
! Returns all monomials of a Lagrange element of degree `order`.
! The element type `elemType` is a triangle or a quadrangle.
! Each monomial gets the variable names `varname1` and `varname2`.
! The monomials follow the order of the exponent table of the element.
!
! Examples
!
! - [test 1](|classes|Monomial2D/examples/Monomials2D_test_1.F90)

INTERFACE
  MODULE FUNCTION func_Monomials2D(order, varname1, varname2, elemType) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree of the element
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, such as `"x"`
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, such as `"y"`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, `Triangle` or `Quadrangle`
    TYPE(Monomial2D_), ALLOCATABLE :: ans(:)
    !! monomials of the element, one per basis function
  END FUNCTION func_Monomials2D
END INTERFACE

INTERFACE Monomials2D
  MODULE PROCEDURE func_Monomials2D
END INTERFACE Monomials2D

PUBLIC :: Monomials2D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Monomial2D_Class
