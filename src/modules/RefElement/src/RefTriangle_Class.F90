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
! date: 9 Aug 2022
! summary:  Reference element for triangle

MODULE RefTriangle_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefTriangle_Class"
PUBLIC :: RefTriangle_
PUBLIC :: RefTrianglePointer_

!----------------------------------------------------------------------------
!                                                   RefTriangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Reference element for a triangle
!
! `RefTriangle_` is the reference element of a triangle with three nodes.
! The three facets are line elements.
! It extends `AbstractRefElement_` and adds no components.
! It implements the three deferred methods.
!
! Call `Initiate` before you use the other methods.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)
! - [test 2](|classes|RefElement/examples/RefCoord_test_1.F90)
! - [test 3](|classes|RefElement/examples/GetFacetElements_test_1.F90)

TYPE, EXTENDS(AbstractRefElement_) :: RefTriangle_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Triangle3`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the three line facets
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the nodes
END TYPE RefTriangle_

!----------------------------------------------------------------------------
!                                            RefTrianglePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a triangle reference element
!
! This type wraps a pointer to a `RefTriangle_`.
! You can build an array of it.

TYPE :: RefTrianglePointer_
  CLASS(RefTriangle_), POINTER :: ptr => NULL()
  !! pointer to the triangle element, null by default
END TYPE RefTrianglePointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the triangle element
!
! This function returns the coordinates of the three nodes.
! The coordinates depend on `baseInterpolation`.
!
! 1. For Lagrange and serendipity interpolation, the triangle is the unit
!    triangle with corners (0,0), (1,0) and (0,1).
! 2. For hierarchy and orthogonal interpolation, the triangle is the
!    biunit triangle.
!
! The first four letters of `baseInterpolation` select the case.
! The names ignore case.
! A `baseContinuity` other than `"H1"` raises an error.
! Hermit interpolation also raises an error.
!
! Changes:
!   - 2026-12-16: All shapes accept the same interpolation names
!
! Examples
!
! - [test 1](|classes|RefElement/examples/RefCoord_test_1.F90)
! - [test 2](|classes|RefElement/examples/RefCoord_test_2.F90)
!
! See also: [[refelem_GetRefDomain]]

INTERFACE
 MODULE FUNCTION refelem_RefCoord(obj, baseInterpolation, baseContinuity)  &
  & RESULT(ans)
    CLASS(RefTriangle_), INTENT(IN) :: obj
    !! triangle element
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis interpolation type, for example `"LagrangePolynomial"`
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! basis continuity, must be `"H1"`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodal coordinates, one column per node, x in the first row
  END FUNCTION refelem_RefCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Returns the name of the triangle element
!
! This function returns the integer element name `Triangle3`.
! You can call it before `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefTriangle_), INTENT(IN) :: obj
    !! triangle element
    INTEGER(I4B) :: ans
    !! element name, always `Triangle3`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-16
! summary: Returns the facet elements of the triangle element
!
! The facets of a triangle are its three edges.
! This routine allocates `ans` with three entries.
! Each entry points to a new `RefLine_`.
! Each line gets the coordinates of its nodes in `obj`.
! It also gets the space dimension of `obj`.
! If `obj` has `baseContinuity` and `baseInterpolation`, each line gets
! them too.
!
! @note
! Call `Initiate` on `obj` first.
! The routine reads the settings of `obj`.
! @endnote
!
! Changes:
!   - 2026-12-16: `obj` can be initiated from `xij` without a basis
!   - 2026-12-16: The facets have the coordinates of their nodes in `obj`
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetFacetElements_test_1.F90)
! - [test 4](|classes|RefElement/examples/GetFacetElements_test_4.F90)
!   for elements initiated from `xij`
!
! See also: [[refelem_InitiateFacetElements]]

INTERFACE
  MODULE SUBROUTINE refelem_GetFacetElements(obj, ans)
    CLASS(RefTriangle_), INTENT(IN) :: obj
    !! triangle element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! the three line facets, allocated with size 3
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefTriangle_Class
