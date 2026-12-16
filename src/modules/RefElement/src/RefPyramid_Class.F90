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
! summary: Reference element for a pyramid

MODULE RefPyramid_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefPyramid_Class"
PUBLIC :: RefPyramidPointer_
PUBLIC :: RefPyramid_

!----------------------------------------------------------------------------
!                                                               RefPyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Reference element for a pyramid
!
! `RefPyramid_` is the reference element of a pyramid with five nodes.
! It has five facets: one quadrangle and four triangles.
! It extends `AbstractRefElement_` and adds no components.
! It fills in the three methods that the parent leaves open.
!
! Call `Initiate` first. Then use the other methods.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)
! - [test 2](|classes|RefElement/examples/RefCoord_test_1.F90)
! - [test 3](|classes|RefElement/examples/GetNNE_test_1.F90)

TYPE, EXTENDS(AbstractRefElement_) :: RefPyramid_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Pyramid5`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the five facets, one quadrangle and four triangles
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the nodes
END TYPE RefPyramid_

!----------------------------------------------------------------------------
!                                                         RefPyramidPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a pyramid reference element
!
! This type wraps a pointer to a `RefPyramid_`.
! You can build an array of it.

TYPE :: RefPyramidPointer_
  CLASS(RefPyramid_), POINTER :: ptr => NULL()
  !! pointer to the pyramid element, null by default
END TYPE RefPyramidPointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the pyramid element
!
! This function returns the coordinates of the five nodes.
! The coordinates depend on `baseInterpolation`.
!
! 1. For Lagrange and serendipity interpolation, you get the unit
!    pyramid. Its apex is at (0.5, 0.5, 1).
! 2. For hierarchy and orthogonal interpolation, you get the biunit
!    pyramid. Its apex is at (0, 0, 1).
!
! The first four letters of `baseInterpolation` select the case.
! The names ignore case.
! Any `baseContinuity` other than `"H1"` raises an error.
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
    CLASS(RefPyramid_), INTENT(IN) :: obj
    !! pyramid element
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis interpolation type, for example `"Lagrange"` or `"Orthogonal"`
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
! summary: Returns the name of the pyramid element
!
! This function returns the integer element name `Pyramid5`.
! You can call it before `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefPyramid_), INTENT(IN) :: obj
    !! pyramid element
    INTEGER(I4B) :: ans
    !! element name, `Pyramid5`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-16
! summary: Returns the facet elements of the pyramid element
!
! The facets of a pyramid are its five faces.
! This routine allocates `ans` with five entries.
! Entry 1 points to a new `RefQuadrangle_`.
! Entries 2 to 5 point to a new `RefTriangle_`.
! `GetTopology` with `xidim=2` returns the faces in the same order.
! Each facet gets the coordinates of its nodes in `obj`.
! It also gets the space dimension of `obj`.
! If `obj` has `baseContinuity` and `baseInterpolation`, each facet gets
! them too.
!
! @note
! Call `Initiate` on `obj` first.
! The routine reads the settings of `obj`.
! @endnote
!
! Changes:
!   - 2026-12-16: The facets get the basis of `obj`
!   - 2026-12-16: `obj` can be initiated from `xij` without a basis
!   - 2026-12-16: The facets have the coordinates of their nodes in `obj`
!
! Examples
!
! - [test 3](|classes|RefElement/examples/GetFacetElements_test_3.F90)
! - [test 4](|classes|RefElement/examples/GetFacetElements_test_4.F90)
!   for elements initiated from `xij`
!
! See also: [[refelem_InitiateFacetElements]]

INTERFACE
  MODULE SUBROUTINE refelem_GetFacetElements(obj, ans)
    CLASS(RefPyramid_), INTENT(IN) :: obj
    !! pyramid element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! the five facets, allocated by the routine
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefPyramid_Class
