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

MODULE Monomial3D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractFunction_Class
USE AbstractBasis_Class
USE Monomial1D_Class
IMPLICIT NONE
PRIVATE
CHARACTER(LEN=*), PARAMETER :: modName = "Monomial3D_Class"

!----------------------------------------------------------------------------
!                                                                Monomial3D_
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 18 Aug 2022
! summary: Monomial3D class is defined

TYPE, EXTENDS(AbstractBasis3D_) :: Monomial3D_
  PRIVATE
  INTEGER(I4B) :: n1 = -1_I4B
  INTEGER(I4B) :: n2 = -1_I4B
  INTEGER(I4B) :: n3 = -1_I4B
CONTAINS
    !!
    !! @ConstructorMethods
    !!
  PROCEDURE, PASS(obj) :: Initiate1 => func_Initiate1
  PROCEDURE, PASS(obj) :: Initiate2 => func_Initiate2
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => func_Deallocate
  FINAL :: func_Final
    !!
    !! @GetMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: EvalScalar => func_Eval
  PROCEDURE, PUBLIC, PASS(obj) :: EvalGradient => func_EvalGradient
  PROCEDURE, PUBLIC, PASS(obj) :: Grad => func_Grad
  GENERIC, PUBLIC :: OPERATOR(.Grad.) => Grad
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForUID => &
    & func_GetStringForUID
  PROCEDURE, PUBLIC, PASS(obj) :: GetDisplayString =>  &
    & func_GetDisplayString
  PROCEDURE, PUBLIC, PASS(obj) :: GetDegree => func_GetDegree
  PROCEDURE, PUBLIC, PASS(obj) :: GetCoeff => func_GetCoeff
    !!
    !! @DisplayMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
    !!
    !! @OperatorMethods
    !!
    !! OPERATOR(*)
    !!
  PROCEDURE, PUBLIC, PASS(obj1) :: MultiplicationObjObj => &
    & func_Multiplication_obj_obj
  GENERIC, PUBLIC :: OPERATOR(*) => MultiplicationObjObj
    !!
    !! @AssignmentMethods
    !!
  PROCEDURE, PUBLIC, PASS(obj) :: AssignObjObj => func_AssignObjObj
  GENERIC, PUBLIC :: ASSIGNMENT(=) => AssignObjObj
    !!
    !! @BasisMethods
    !!
END TYPE Monomial3D_

PUBLIC :: Monomial3D_

!----------------------------------------------------------------------------
!                                                         Monomial3DPointer_
!----------------------------------------------------------------------------

TYPE :: Monomial3DPointer_
  CLASS(Monomial3D_), POINTER :: ptr => NULL()
END TYPE Monomial3DPointer_

PUBLIC :: Monomial3DPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Initializes a monomial from powers and variable names.
!
! Sets the monomial to `x**n1 * y**n2 * z**n3`. `varname1`, `varname2`
! and `varname3` give the names of the variables. The routine drops
! trailing blanks of the names.
!
! The routine also sets the unique identifier of the monomial from the
! powers and the names.
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Initiate_test_1.F90)
!
! See also: [[func_Initiate2]]

INTERFACE
  MODULE ELEMENTAL SUBROUTINE func_Initiate1(obj, n1, n2, n3, &
    & varname1, varname2, varname3)
    CLASS(Monomial3D_), INTENT(INOUT) :: obj
    !! the monomial to initialize
    INTEGER(I4B), INTENT(IN) :: n1
    !! power of variable 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! power of variable 2
    INTEGER(I4B), INTENT(IN) :: n3
    !! power of variable 3
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of variable 1
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of variable 2
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of variable 3
  END SUBROUTINE func_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Initializes a monomial from three `Monomial1D_` objects.
!
! Takes the power and the variable name of each of `f1`, `f2` and `f3`.
! The monomial is the product `f1 * f2 * f3`.
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Initiate_test_1.F90)
!
! See also: [[func_Initiate1]]

INTERFACE
  MODULE ELEMENTAL SUBROUTINE func_Initiate2(obj, f1, f2, f3)
    CLASS(Monomial3D_), INTENT(INOUT) :: obj
    !! the monomial to initialize, `obj = f1 * f2 * f3`
    CLASS(Monomial1D_), INTENT(IN) :: f1
    !! monomial for the first variable
    CLASS(Monomial1D_), INTENT(IN) :: f2
    !! monomial for the second variable
    CLASS(Monomial1D_), INTENT(IN) :: f3
    !! monomial for the third variable
  END SUBROUTINE func_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                             Monomial3D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a monomial built from powers and variable names.
!
! The monomial is `x**n1 * y**n2 * z**n3`. `varname1`, `varname2` and
! `varname3` give the names of the variables.
!
! Returns:
!   ans : `Monomial3D_` - the monomial
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Monomial3D_test_1.F90)
!
! See also: [[func_Monomial3D2]], [[func_Initiate1]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Monomial3D1(n1, n2, n3, &
    & varname1, varname2, varname3) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! power of variable 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! power of variable 2
    INTEGER(I4B), INTENT(IN) :: n3
    !! power of variable 3
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of variable 1
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of variable 2
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of variable 3
    TYPE(Monomial3D_) :: ans
    !! the monomial `x**n1 * y**n2 * z**n3`
  END FUNCTION func_Monomial3D1
END INTERFACE

INTERFACE Monomial3D
  MODULE PROCEDURE func_Monomial3D1
END INTERFACE Monomial3D

PUBLIC :: Monomial3D

!----------------------------------------------------------------------------
!                                             Monomial3D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a monomial built from three `Monomial1D_` objects.
!
! The powers and variable names come from `f1`, `f2` and `f3`.
! The result is the product `f1 * f2 * f3`.
!
! Returns:
!   ans : `Monomial3D_` - the monomial
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Monomial3D_test_1.F90)
!
! See also: [[func_Monomial3D1]], [[func_Initiate2]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Monomial3D2(f1, f2, f3) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: f1
    !! monomial for the first variable
    CLASS(Monomial1D_), INTENT(IN) :: f2
    !! monomial for the second variable
    CLASS(Monomial1D_), INTENT(IN) :: f3
    !! monomial for the third variable
    TYPE(Monomial3D_) :: ans
    !! the monomial `f1 * f2 * f3`
  END FUNCTION func_Monomial3D2
END INTERFACE

INTERFACE Monomial3D
  MODULE PROCEDURE func_Monomial3D2
END INTERFACE Monomial3D

!----------------------------------------------------------------------------
!                                     Monomial3D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a pointer to a new monomial built from powers and
!   variable names.
!
! Allocates a new `Monomial3D_` and initializes it with the given powers
! and variable names. The monomial is `x**n1 * y**n2 * z**n3`.
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Returns:
!   ans : pointer to `Monomial3D_` - the new monomial
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Monomial3D_Pointer_test_1.F90)
!
! See also: [[func_Monomial3D_Pointer2]], [[func_Initiate1]]

INTERFACE
  MODULE FUNCTION func_Monomial3D_Pointer1(n1, n2, n3, &
    & varname1, varname2, varname3) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! power of variable 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! power of variable 2
    INTEGER(I4B), INTENT(IN) :: n3
    !! power of variable 3
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of variable 1
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of variable 2
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of variable 3
    CLASS(Monomial3D_), POINTER :: ans
    !! the new monomial
  END FUNCTION func_Monomial3D_Pointer1
END INTERFACE

INTERFACE Monomial3D_Pointer
  MODULE PROCEDURE func_Monomial3D_Pointer1
END INTERFACE Monomial3D_Pointer

PUBLIC :: Monomial3D_Pointer

!----------------------------------------------------------------------------
!                                      Monomial3D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a pointer to a new monomial built from three
!   `Monomial1D_` objects.
!
! Allocates a new `Monomial3D_` and initializes it from `f1`, `f2` and
! `f3`. The powers and variable names come from these objects.
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Returns:
!   ans : pointer to `Monomial3D_` - the new monomial
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Monomial3D_Pointer_test_1.F90)
!
! See also: [[func_Monomial3D_Pointer1]], [[func_Initiate2]]

INTERFACE
  MODULE FUNCTION func_Monomial3D_Pointer2(f1, f2, f3) RESULT(ans)
    CLASS(Monomial1D_), INTENT(IN) :: f1
    !! monomial for the first variable
    CLASS(Monomial1D_), INTENT(IN) :: f2
    !! monomial for the second variable
    CLASS(Monomial1D_), INTENT(IN) :: f3
    !! monomial for the third variable
    CLASS(Monomial3D_), POINTER :: ans
    !! the new monomial
  END FUNCTION func_Monomial3D_Pointer2
END INTERFACE

INTERFACE Monomial3D_Pointer
  MODULE PROCEDURE func_Monomial3D_Pointer2
END INTERFACE Monomial3D_Pointer

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Deallocates the data of the monomial.
!
! Resets the powers `n1`, `n2` and `n3` to `-1`. It also clears the
! data of the parent class.
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(Monomial3D_), INTENT(INOUT) :: obj
    !! the monomial to deallocate
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE Monomial3DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE Monomial3DDeallocate

PUBLIC :: Monomial3DDeallocate

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of `Monomial3D_`.
!
! Calls `Deallocate` on the object.

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(Monomial3D_), INTENT(INOUT) :: obj
    !! the object to finalize
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Eval@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Evaluates the monomial at the point `(x, y, z)`.
!
! Returns `x**n1 * y**n2 * z**n3`, where `n1`, `n2` and `n3` are the
! powers stored in `obj`.
!
! Returns:
!   ans : REAL(DFP) - value of the monomial at `(x, y, z)`
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/EvalScalar_test_1.F90)
!
! See also: [[func_EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_eval(obj, x, y, z) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x, y, z
    !! coordinates of the point
    REAL(DFP) :: ans
    !! value of the monomial
  END FUNCTION func_eval
END INTERFACE

!----------------------------------------------------------------------------
!                                                   EvalGradient@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Evaluates one partial derivative of the monomial.
!
! Returns the derivative of the monomial with respect to the variable
! `dim`, evaluated at `(x, y, z)`.
!
! @note
! `dim = 1` selects `x` and `dim = 2` selects `y`. Any other value
! selects `z`. The routine does not check `dim`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - value of the partial derivative
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/EvalGradient_test_1.F90)
!
! See also: [[func_eval]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_EvalGradient(obj, x, y, z, dim) &
    & RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP), INTENT(IN) :: x
    !! first coordinate of the point
    REAL(DFP), INTENT(IN) :: y
    !! second coordinate of the point
    REAL(DFP), INTENT(IN) :: z
    !! third coordinate of the point
    INTEGER(I4B), INTENT(IN) :: dim
    !! variable to differentiate, 1 for `x`, 2 for `y`, 3 for `z`
    REAL(DFP) :: ans
    !! value of the partial derivative
  END FUNCTION func_EvalGradient
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Grad@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the monomial with one power lowered by one.
!
! Returns a monomial whose power in the variable `dim` is one less than
! in `obj`. The other powers and the variable names stay the same.
! The power never goes below zero.
!
! Use `obj%Grad(dim)` or `obj .Grad. dim`.
!
! @warning
! The result is not the partial derivative. A monomial always has
! coefficient 1, so the result differs in two cases:
!
! - The result has no factor `n`. For `x**3`, it is `x**2`, not
!   `3*x**2`.
! - A power of 0 stays 0. For `y**2` and `dim = 1`, the result is
!   `y**2`, but the derivative is 0.
!
! Use [[func_EvalGradient]] to get the value of the derivative.
! @endwarning
!
! @note
! `dim = 1` selects `x` and `dim = 2` selects `y`. Any other value
! selects `z`. The routine does not check `dim`.
! @endnote
!
! Returns:
!   ans : `Monomial3D_` - the monomial with the lowered power
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Grad_test_1.F90)
!
! See also: [[func_EvalGradient]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_Grad(obj, dim) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    INTEGER(I4B), INTENT(IN) :: dim
    !! variable whose power drops, 1 for `x`, 2 for `y`, 3 for `z`
    TYPE(Monomial3D_) :: ans
    !! the monomial with the lowered power
  END FUNCTION func_Grad
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetStringForUID@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a string that identifies the monomial.
!
! The string joins the variable names and powers with `*`.
! For `x**2 * y**0 * z**1`, it is `x^2*y^0*z^1`.
! All three powers appear, even when they are zero.
!
! Returns:
!   ans : String - the identifying string
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/GetStringForUID_test_1.F90)
!
! See also: [[func_GetDisplayString]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetStringForUID(obj) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(String) :: ans
    !! the identifying string
  END FUNCTION func_GetStringForUID
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetDisplayString@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns a short readable string of the monomial.
!
! The string lists each variable name with its power, separated by
! one space. For `x**2 * y**0 * z**1`, it is `x^2 z^1`.
! Variables with power zero do not appear.
! If all powers are zero, the string is `1`.
!
! Returns:
!   ans : String - the display string
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/GetDisplayString_test_1.F90)
! - [test 2](|classes|Monomial3D/examples/GetDisplayString_test_2.F90)
!
! See also: [[func_GetStringForUID]], [[func_Display]]

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetDisplayString(obj) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    TYPE(String) :: ans
    !! the display string
  END FUNCTION func_GetDisplayString
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetDegree@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the powers of the monomial in `x`, `y` and `z`.
!
! Returns:
!   ans : INTEGER(I4B) - the powers `[n1, n2, n3]`
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/GetDegree_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION func_GetDegree(obj) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    INTEGER(I4B) :: ans(3)
    !! powers of the three variables
  END FUNCTION func_GetDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetCoeff@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficient of the monomial, which is always 1.
!
! Returns:
!   ans : REAL(DFP) - the value 1
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/GetDegree_test_1.F90)

INTERFACE
  MODULE ELEMENTAL FUNCTION func_GetCoeff(obj) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    REAL(DFP) :: ans
    !! the coefficient, always 1
  END FUNCTION func_GetCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Prints the monomial with a message.
!
! Prints the message `msg` and then the display string of the monomial.
! The optional `unitno` selects the unit to write to.
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Display_test_1.F90)
!
! See also: [[func_GetDisplayString]]

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(Monomial3D_), INTENT(IN) :: obj
    !! the monomial
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the monomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to write to
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                             Multiplication@OperatorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Multiplies two monomials.
!
! Adds the powers of `obj1` and `obj2` variable by variable.
! The result takes the variable names of `obj1`.
!
! @note
! Both monomials must use the same names in the same order. A debug
! build raises an error if the names differ.
! @endnote
!
! Returns:
!   ans : `Monomial3D_` - the product monomial
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Multiplication_test_1.F90)
! - [test 2](|classes|Monomial3D/examples/Multiplication_test_2.F90)

INTERFACE
  MODULE IMPURE ELEMENTAL FUNCTION func_Multiplication_obj_obj( &
    & obj1, obj2) RESULT(ans)
    CLASS(Monomial3D_), INTENT(IN) :: obj1
    !! first factor
    CLASS(Monomial3D_), INTENT(IN) :: obj2
    !! second factor
    TYPE(Monomial3D_) :: ans
    !! the product
  END FUNCTION func_Multiplication_obj_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Copies one monomial into another.
!
! Copies the powers, the variable names and the `uid` of `obj2`
! into `obj`.
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Assign_test_1.F90)
!
! See also: [[func_AssignObjVecObjVec]]

INTERFACE
  MODULE PURE SUBROUTINE func_AssignObjObj(obj, obj2)
    CLASS(Monomial3D_), INTENT(INOUT) :: obj
    !! the monomial that receives the copy
    CLASS(Monomial3D_), INTENT(IN) :: obj2
    !! the monomial to copy
  END SUBROUTINE func_AssignObjObj
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Assign@AssignMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Copies an array of monomials into another array.
!
! If `obj` has no memory yet, the routine allocates it with the size
! of `obj2`. If `obj` has a different size, the routine reallocates it.
! Then the routine copies the monomials one by one.
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Assign_test_1.F90)
!
! See also: [[func_AssignObjObj]]

INTERFACE
  MODULE PURE SUBROUTINE func_AssignObjVecObjVec(obj, obj2)
    CLASS(Monomial3D_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array that receives the copy
    CLASS(Monomial3D_), INTENT(IN) :: obj2(:)
    !! array to copy
  END SUBROUTINE func_AssignObjVecObjVec
END INTERFACE

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE func_AssignObjVecObjVec
END INTERFACE ASSIGNMENT(=)

PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                   Monomials3D@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-13
! summary: Returns the monomials that span a Lagrange polynomial space.
!
! Returns one monomial for each power triple that belongs to a Lagrange
! polynomial of the given `order` on the element `elemType`.
! The monomials carry the variable names `varname1`, `varname2` and
! `varname3`. The powers come from `LagrangeDegree(order, elemType)`.
!
! @note
! `LagrangeDegree` does not support prisms and pyramids yet. For them
! the result has size 0.
! @endnote
!
! Returns:
!   ans : `Monomial3D_` - the monomials, in an allocatable array
!
! Examples
!
! - [test 1](|classes|Monomial3D/examples/Monomials3D_test_1.F90)

INTERFACE
  MODULE FUNCTION func_Monomials3D(order, varname1, varname2, &
    & varname3, elemType) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable, for example "x"
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable, for example "y"
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable, for example "z"
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Tetrahedron` or `Hexahedron`
    TYPE(Monomial3D_), ALLOCATABLE :: ans(:)
    !! the monomials, allocated by the function
  END FUNCTION func_Monomials3D
END INTERFACE

INTERFACE Monomials3D
  MODULE PROCEDURE func_Monomials3D
END INTERFACE Monomials3D

PUBLIC :: Monomials3D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Monomial3D_Class
