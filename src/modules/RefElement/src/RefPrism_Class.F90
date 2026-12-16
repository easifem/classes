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
! summary: Reference element for a prism

MODULE RefPrism_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefPrism_Class"
PUBLIC :: RefPrism_
PUBLIC :: RefPrismPointer_

!----------------------------------------------------------------------------
!                                                   RefPrism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Reference element for a prism
!
! `RefPrism_` is the reference element of a prism with six nodes.
! The five facets are two triangles and three quadrangles.
! It extends `AbstractRefElement_` and adds no components.
! It implements the three deferred methods.
!
! Call `Initiate` before you use the other methods.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)
! - [test 2](|classes|RefElement/examples/GetNNE_test_1.F90)
! - [test 3](|classes|RefElement/examples/GetElementTopology_test_1.F90)

TYPE, EXTENDS(AbstractRefElement_) :: RefPrism_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Prism6`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the five facets, two triangles and three quadrangles
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the nodes
END TYPE RefPrism_

!----------------------------------------------------------------------------
!                                            RefPrismPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a prism reference element
!
! This type wraps a pointer to a `RefPrism_`.
! You can build an array of it.

TYPE :: RefPrismPointer_
  CLASS(RefPrism_), POINTER :: ptr => NULL()
  !! pointer to the prism element, null by default
END TYPE RefPrismPointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the prism element
!
! This function returns the coordinates of the six nodes.
! The coordinates depend on `baseInterpolation`.
!
! 1. For Lagrange and serendipity interpolation, the prism is the unit
!    prism.
! 2. For hierarchy and orthogonal interpolation, the prism is the biunit
!    prism.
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
! - [test 2](|classes|RefElement/examples/RefCoord_test_2.F90)
!
! See also: [[refelem_GetRefDomain]]

INTERFACE
  MODULE FUNCTION refelem_RefCoord(obj, baseInterpolation, baseContinuity) &
    & RESULT(ans)
    CLASS(RefPrism_), INTENT(IN) :: obj
    !! prism element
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
! summary: Returns the name of the prism element
!
! This function returns the integer element name `Prism6`.
! You can call it before `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefPrism_), INTENT(IN) :: obj
    !! prism element
    INTEGER(I4B) :: ans
    !! element name, `Prism6`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-16
! summary: Returns the facet elements of the prism element
!
! The facets of a prism are its five faces.
! This routine allocates `ans` with five entries.
! Entries 1 and 5 point to a new `RefTriangle_`.
! Entries 2, 3 and 4 point to a new `RefQuadrangle_`.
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
! - [test 2](|classes|RefElement/examples/GetFacetElements_test_2.F90)
! - [test 4](|classes|RefElement/examples/GetFacetElements_test_4.F90)
!   for elements initiated from `xij`
!
! See also: [[refelem_InitiateFacetElements]]

INTERFACE
  MODULE SUBROUTINE refelem_GetFacetElements(obj, ans)
    CLASS(RefPrism_), INTENT(IN) :: obj
    !! prism element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! the five facets, allocated by the routine
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefPrism_Class
