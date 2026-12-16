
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

MODULE LagrangeSpace3D_Class
USE String_Class, ONLY: String
USE GlobalData
USE AbstractPolynomialSpace3D_Class
USE Lagrange3D_Class, ONLY: Lagrange3D_
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                          LagrangeSpace3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: A space of Lagrange polynomials in three variables
!
! `LagrangeSpace3D_` extends `AbstractPolynomialSpace3D_`.
! It holds one Lagrange basis function for each interpolation point.
! The private array `x` holds the basis functions.
! The parent type stores the order of the space.
!
! Use `Initiate` to build the space and `Deallocate` to free it.
! The function `LagrangeSpace3D` returns a space directly.
!
! See also: [[AbstractPolynomialSpace3D_]]

TYPE, EXTENDS(AbstractPolynomialSpace3D_) :: LagrangeSpace3D_
  PRIVATE
  TYPE(Lagrange3D_), ALLOCATABLE :: x(:)
  !! the Lagrange basis functions, one for each interpolation point
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => func_Initiate
  !! Initiate from the interpolation points
  PROCEDURE, PUBLIC, PASS(obj) :: Deallocate => func_Deallocate
  !! Free the data
  PROCEDURE, PUBLIC, PASS(obj) :: Display => func_Display
  !! Display the space
  FINAL :: func_Final
END TYPE LagrangeSpace3D_

PUBLIC :: LagrangeSpace3D_

!----------------------------------------------------------------------------
!                                                    LagrangeSpace3DPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wrapper that holds a pointer to a `LagrangeSpace3D_`
!
! Use it to build arrays of pointers to Lagrange spaces.
! The pointer `ptr` is not associated at first.

TYPE :: LagrangeSpace3DPointer_
  CLASS(LagrangeSpace3D_), POINTER :: ptr => NULL()
  !! pointer to a Lagrange space
END TYPE LagrangeSpace3DPointer_

PUBLIC :: LagrangeSpace3DPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiates a Lagrange space from the interpolation points
!
! Builds one Lagrange basis function for each point of `x`.
! The `i`-th basis function is 1 at point `i` and 0 at the other points.
! The space stores `order` as its order.
! If `obj` already holds a space, the new space replaces it.
!
! @note
! `SIZE(x, 2)` must equal the number of points that `elemType` has at
! the given `order`. A debug build raises an error if it does not.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Initiate_test_1.F90)
! - [test 2](|classes|Lagrange3D/examples/Initiate_test_2.F90)
! - [test 3](|classes|Lagrange3D/examples/Initiate_test_3.F90)
!
! See also: [[LagrangeSpace3D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Initiate(obj, x, order, varname1, varname2, &
    & varname3, elemType)
    CLASS(LagrangeSpace3D_), INTENT(INOUT) :: obj
    !! the Lagrange space to initiate
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, `x(:, j)` is point `j`, so
    !! `SIZE(x, 1) = 3`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
  END SUBROUTINE func_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    LagrangeSpace3D@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Returns a Lagrange space from the interpolation points
!
! Returns a space with one Lagrange basis function per point of `x`.
! It initiates the result with [[LagrangeSpace3D_:Initiate]].
!
! Returns:
!   ans : `LagrangeSpace3D_` - the Lagrange space
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/LagrangeSpace3D_test_1.F90)
!
! See also: [[LagrangeSpace3D_:Initiate]]

INTERFACE
  MODULE FUNCTION LagrangeSpace3D1(x, order, varname1, &
      & varname2, varname3, elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, `x(:, j)` is point `j`, so
    !! `SIZE(x, 1) = 3`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
    TYPE(LagrangeSpace3D_) :: ans
    !! the Lagrange space
  END FUNCTION LagrangeSpace3D1
END INTERFACE

INTERFACE LagrangeSpace3D
  MODULE PROCEDURE LagrangeSpace3D1
END INTERFACE LagrangeSpace3D

PUBLIC :: LagrangeSpace3D

!----------------------------------------------------------------------------
!                                           LagrangeSpace3D_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Returns a pointer to a new Lagrange space
!
! Allocates a new `LagrangeSpace3D_` and initiates it with
! [[LagrangeSpace3D_:Initiate]].
! The caller must deallocate the pointer.
!
! Returns:
!   ans : `LagrangeSpace3D_` pointer - the new Lagrange space
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/LagrangeSpace3D_Pointer_test_1.F90)
!
! See also: [[LagrangeSpace3D_:Initiate]]

INTERFACE
  MODULE FUNCTION LagrangeSpace3D_Pointer1(x, order, varname1, &
    & varname2, varname3, elemType) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! interpolation points, `x(:, j)` is point `j`, so
    !! `SIZE(x, 1) = 3`
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order
    CHARACTER(LEN=*), INTENT(IN) :: varname1
    !! name of the first variable
    CHARACTER(LEN=*), INTENT(IN) :: varname2
    !! name of the second variable
    CHARACTER(LEN=*), INTENT(IN) :: varname3
    !! name of the third variable
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron` or `Hexahedron`
    CLASS(LagrangeSpace3D_), POINTER :: ans
    !! pointer to the new Lagrange space
  END FUNCTION LagrangeSpace3D_Pointer1
END INTERFACE

INTERFACE LagrangeSpace3D_Pointer
  MODULE PROCEDURE LagrangeSpace3D_Pointer1
END INTERFACE LagrangeSpace3D_Pointer

PUBLIC :: LagrangeSpace3D_Pointer

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Frees the data of a Lagrange space
!
! Deallocates every basis function and the array that holds them.
! It also clears the data of the parent type.
! The space is empty afterwards.
! Calling it on an empty space does nothing.
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE func_Deallocate(obj)
    CLASS(LagrangeSpace3D_), INTENT(INOUT) :: obj
    !! the Lagrange space to free
  END SUBROUTINE func_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Final@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-04
! summary: Finalizer of a Lagrange space
!
! The compiler calls this routine when a `LagrangeSpace3D_` object goes
! out of scope or when you deallocate it. Do not call it yourself.
! It frees the data of the space.
!
! See also: [[LagrangeSpace3D_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE func_Final(obj)
    TYPE(LagrangeSpace3D_), INTENT(INOUT) :: obj
    !! the Lagrange space to finalize
  END SUBROUTINE func_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays a Lagrange space
!
! Writes the data of the parent type first, such as the order.
! If the space holds basis functions, it then writes their number.
! After that it writes each basis function as `N(i)=`.
! For an empty space it writes the data of the parent type and stops.
!
! @note
! The text in `msg` is not written at present.
! @endnote
!
! Examples
!
! - [test 1](|classes|Lagrange3D/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE func_Display(obj, msg, unitno)
    CLASS(LagrangeSpace3D_), INTENT(IN) :: obj
    !! the Lagrange space to display
    CHARACTER(LEN=*), INTENT(IN) :: msg
    !! message for the output; it is not written at present
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output
  END SUBROUTINE func_Display
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LagrangeSpace3D_Class
