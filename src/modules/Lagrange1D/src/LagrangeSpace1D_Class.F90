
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
! date: 27 Aug 2022
! summary: Space of Lagrange polynomial is defined

MODULE LagrangeSpace1D_Class
USE AbstractPolynomialSpace1D_Class, ONLY: AbstractPolynomialSpace1D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Lagrange1D_Class, ONLY: Lagrange1D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                          LagrangeSpace1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Space of Lagrange polynomials in one dimension
!
! `LagrangeSpace1D_` holds the Lagrange basis polynomials of a set of
! points. It extends `AbstractPolynomialSpace1D_`, which stores the
! order. Each basis polynomial is 1 at one point and 0 at every other
! point.
!
! Create the space with `Initiate`, or with the functions
! `LagrangeSpace1D` and `LagrangeSpace1D_Pointer`. Free it with
! `Deallocate`. The finalizer calls `Deallocate` too.
!
! `GetTotalBasis` returns the number of basis polynomials. `GetBasis`
! returns one of them, which you can then evaluate.
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/LagrangeSpace1D_test_1.F90)
!
! See also: [[LagrangeSpace1D_:Initiate]], [[LagrangeSpace1D_:GetBasis]]

TYPE, EXTENDS(AbstractPolynomialSpace1D_) :: LagrangeSpace1D_
  PRIVATE
  TYPE(Lagrange1D_), ALLOCATABLE :: x(:)
  !! basis polynomials, one for each point
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiates the space from a set of points
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => obj_Deallocate
  !! Deallocates the data of the space
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the space
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalBasis => obj_GetTotalBasis
  !! Returns the number of basis polynomials
  PROCEDURE, PUBLIC, PASS(obj) :: GetBasis => obj_GetBasis
  !! Returns a copy of the i-th basis polynomial
  FINAL :: obj_Final
  !! Finalizer
END TYPE LagrangeSpace1D_

PUBLIC :: LagrangeSpace1D_

!----------------------------------------------------------------------------
!                                                    LagrangeSpace1DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper of `LagrangeSpace1D_`
!
! Use it to build arrays of pointers to `LagrangeSpace1D_` objects.

TYPE :: LagrangeSpace1DPointer_
  CLASS(LagrangeSpace1D_), POINTER :: ptr => NULL()
  !! pointer to a Lagrange space, null by default
END TYPE LagrangeSpace1DPointer_

PUBLIC :: LagrangeSpace1DPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiates the Lagrange space from a set of points
!
! Builds one Lagrange basis polynomial for each point in `x`. The i-th
! polynomial is 1 at `x(i)` and 0 at every other point. The routine
! also sets the order of the space to `order`.
!
! You can call `Initiate` again on the same object. The new basis
! replaces the old one.
!
! @note
! `SIZE(x)` must equal `order + 1`. Debug builds check it.
! @endnote
!
! Changes:
!   - 2026-12-16: A second call replaces the old basis
!   - 2026-12-16: Debug builds check that `SIZE(x)` is `order + 1`
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Initiate_test_4.F90)
! - [test 2](|classes|Lagrange1D/examples/Initiate_test_5.F90)
! - [test 3](|classes|Lagrange1D/examples/Initiate_test_6.F90)
!
! See also: [[LagrangeSpace1D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, x, order, varname)
    CLASS(LagrangeSpace1D_), INTENT(INOUT) :: obj
    !! the Lagrange space
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points, `SIZE(x) = order + 1`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the space
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomials, for example "x"
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                         LagrangeSpace1D@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Returns the Lagrange space of a set of points
!
! Returns a `LagrangeSpace1D_` built from the points `x`. Call it through
! the generic name `LagrangeSpace1D`.
!
! @note
! `SIZE(x)` must equal `order + 1`. Debug builds check it.
! @endnote
!
! Returns:
!   ans : `LagrangeSpace1D_` - the Lagrange space
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/LagrangeSpace1D_test_1.F90)
!
! See also: [[LagrangeSpace1D_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_LagrangeSpace1D1(x, order, varname) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points, `SIZE(x) = order + 1`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the space
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomials, for example "x"
    TYPE(LagrangeSpace1D_) :: ans
    !! the Lagrange space
  END FUNCTION obj_LagrangeSpace1D1
END INTERFACE

INTERFACE LagrangeSpace1D
  MODULE PROCEDURE obj_LagrangeSpace1D1
END INTERFACE LagrangeSpace1D

PUBLIC :: LagrangeSpace1D

!----------------------------------------------------------------------------
!                                 LagrangeSpace1D_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Returns a pointer to the Lagrange space of a set of points
!
! Allocates a new `LagrangeSpace1D_`, initiates it from the points `x`
! and returns a pointer to it. Call it through the generic name
! `LagrangeSpace1D_Pointer`.
!
! @note
! `SIZE(x)` must equal `order + 1`. Debug builds check it.
! @endnote
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Returns:
!   ans : `LagrangeSpace1D_` pointer - the new Lagrange space
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/LagrangeSpace1D_Pointer_test_1.F90)
!
! See also: [[LagrangeSpace1D_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_LagrangeSpace1D_Pointer1(x, order, varname) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! interpolation points, `SIZE(x) = order + 1`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the space
    CHARACTER(LEN=*), INTENT(IN) :: varname
    !! name of the variable of the polynomials, for example "x"
    CLASS(LagrangeSpace1D_), POINTER :: ans
    !! pointer to the new Lagrange space
  END FUNCTION obj_LagrangeSpace1D_Pointer1
END INTERFACE

INTERFACE LagrangeSpace1D_Pointer
  MODULE PROCEDURE obj_LagrangeSpace1D_Pointer1
END INTERFACE LagrangeSpace1D_Pointer

PUBLIC :: LagrangeSpace1D_Pointer

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Deallocates the data of the Lagrange space
!
! Frees the basis polynomials and the data of the parent space.
! `Initiate` calls this routine first.
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Deallocate_test_1.F90)
!
! See also: [[LagrangeSpace1D_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LagrangeSpace1D_), INTENT(INOUT) :: obj
    !! the Lagrange space
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of the Lagrange space
!
! Frees the data of the Lagrange space when the object goes out of scope.
! The compiler calls it; do not call it yourself.
!
! See also: [[LagrangeSpace1D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(LagrangeSpace1D_), INTENT(INOUT) :: obj
    !! the Lagrange space
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays the Lagrange space
!
! Writes `msg` first, then the data of the parent space.
! If the basis polynomials exist, it then writes their number.
! After that it writes each basis polynomial, labelled `N(i)=`.
!
! Changes:
!   - 2026-12-16: Writes `msg`
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/Display_test_1.F90)
!
! See also: [[LagrangeSpace1D_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LagrangeSpace1D_), INTENT(IN) :: obj
    !! the Lagrange space
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message, written before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalBasis@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the number of basis polynomials of the Lagrange space
!
! Returns the number of basis polynomials. It equals the number of points
! given to `Initiate`. The result is 0 when the space is empty.
!
! Returns:
!   ans : INTEGER(I4B) - number of basis polynomials
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/GetTotalBasis_test_1.F90)
!
! See also: [[LagrangeSpace1D_:GetBasis]]

INTERFACE
  MODULE FUNCTION obj_GetTotalBasis(obj) RESULT(ans)
    CLASS(LagrangeSpace1D_), INTENT(IN) :: obj
    !! the Lagrange space
    INTEGER(I4B) :: ans
    !! number of basis polynomials, 0 for an empty space
  END FUNCTION obj_GetTotalBasis
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetBasis@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the i-th basis polynomial of the Lagrange space
!
! Returns a copy of the i-th basis polynomial. It is 1 at the i-th point
! of the space and 0 at every other point.
!
! Store the result in a `Lagrange1D_` variable. Then call its methods,
! for example `EvalScalar` or `EvalGradient`. Changes to the copy do not
! affect the space.
!
! @note
! `i` must be between 1 and `GetTotalBasis()`. Debug builds check it.
! @endnote
!
! Returns:
!   ans : `Lagrange1D_` - copy of the i-th basis polynomial
!
! Examples
!
! - [test 1](|classes|Lagrange1D/examples/GetBasis_test_1.F90)
!
! See also: [[LagrangeSpace1D_:GetTotalBasis]], [[Lagrange1D_]]

INTERFACE
  MODULE FUNCTION obj_GetBasis(obj, i) RESULT(ans)
    CLASS(LagrangeSpace1D_), INTENT(IN) :: obj
    !! the Lagrange space
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the basis polynomial, 1 <= i <= `GetTotalBasis()`
    TYPE(Lagrange1D_) :: ans
    !! copy of the i-th basis polynomial
  END FUNCTION obj_GetBasis
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LagrangeSpace1D_Class
