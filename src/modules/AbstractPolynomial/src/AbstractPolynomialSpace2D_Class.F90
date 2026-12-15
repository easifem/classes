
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
! date: 2022-08-27
! summary: Abstract type for a two-dimensional space of polynomials.

MODULE AbstractPolynomialSpace2D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractBasis_Class
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                 AbstractPolynomialSpace2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Abstract type for a two-dimensional space of polynomials.
!
! This type stores the order of the space and nothing else.
! Extend it to define a concrete polynomial space.
! The order is zero by default.

TYPE, ABSTRACT :: AbstractPolynomialSpace2D_
  PRIVATE
  INTEGER(I4B) :: n = 0_I4B
  !! order of the space; default 0
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => func_Deallocate
  !! resets the order to zero
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
  !! prints the order of the space
  PROCEDURE, PUBLIC, PASS(obj) :: setParam => func_setParam
  !! sets the order of the space
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => func_GetParam
  !! gets the order of the space
END TYPE AbstractPolynomialSpace2D_

PUBLIC :: AbstractPolynomialSpace2D_

!----------------------------------------------------------------------------
!                                           AbstractPolynomialSpace2DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to an `AbstractPolynomialSpace2D_` object.
!
! Use this type to build arrays of pointers to polynomial spaces.

TYPE :: AbstractPolynomialSpace2DPointer_
  CLASS(AbstractPolynomialSpace2D_), POINTER :: ptr => NULL()
END TYPE AbstractPolynomialSpace2DPointer_

PUBLIC :: AbstractPolynomialSpace2DPointer_

!----------------------------------------------------------------------------
!                                            Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Resets the order of the polynomial space to zero.
!
! This routine sets the order of the space to 0.
!
! Examples
!
! - [test 2](|classes|AbstractPolynomial/examples/Deallocate_test_2.F90)

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(AbstractPolynomialSpace2D_), INTENT(INOUT) :: obj
    !! the polynomial space to reset
  END SUBROUTINE func_Deallocate
END INTERFACE

INTERFACE AbstractPolynomialSpace2DDeallocate
  MODULE PROCEDURE func_Deallocate
END INTERFACE AbstractPolynomialSpace2DDeallocate

PUBLIC :: AbstractPolynomialSpace2DDeallocate

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Prints the order of the polynomial space.
!
! This routine prints the message `msg`, then the order of the space
! with the label `order=`.
!
! Examples
!
! - [test 2](|classes|AbstractPolynomial/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(AbstractPolynomialSpace2D_), INTENT(IN) :: obj
    !! the polynomial space to print
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message printed before the order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file
  END SUBROUTINE func_Display
END INTERFACE

INTERFACE AbstractPolynomialSpace2DDisplay
  MODULE PROCEDURE func_Display
END INTERFACE AbstractPolynomialSpace2DDisplay

PUBLIC :: AbstractPolynomialSpace2DDisplay

!----------------------------------------------------------------------------
!                                                       setParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-08
! summary: Sets the order of the polynomial space.
!
! This routine sets the order of the space to `n`.
! If `n` is absent, the order does not change.
!
! Examples
!
! - [test 2](|classes|AbstractPolynomial/examples/SetParam_test_2.F90)

INTERFACE
  MODULE PURE SUBROUTINE func_SetParam(obj, n)
    CLASS(AbstractPolynomialSpace2D_), INTENT(INOUT) :: obj
    !! the polynomial space to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: n
    !! order of the space
  END SUBROUTINE func_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Gets the order of the polynomial space.
!
! This routine returns the order of the space in `n`.
! If `n` is absent, the routine does nothing.
!
! Examples
!
! - [test 2](|classes|AbstractPolynomial/examples/GetParam_test_2.F90)
!
! See also: [[AbstractPolynomialSpace2D_:setParam]]

INTERFACE
  MODULE PURE SUBROUTINE func_GetParam(obj, n)
    CLASS(AbstractPolynomialSpace2D_), INTENT(IN) :: obj
    !! the polynomial space to read
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: n
    !! order of the space
  END SUBROUTINE func_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractPolynomialSpace2D_Class
