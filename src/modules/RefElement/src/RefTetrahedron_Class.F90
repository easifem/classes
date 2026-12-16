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
! summary: Reference element for tetrahedron is implemented

MODULE RefTetrahedron_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefTetrahedron_Class"
PUBLIC :: RefTetrahedron_
PUBLIC :: RefTetrahedronPointer_

!----------------------------------------------------------------------------
!                                                   RefTetrahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 9 Aug 2022
! summary: Reference element for a tetrahedron
!
! `RefTetrahedron_` is the reference element of a tetrahedron with four
! nodes.
! The four facets are triangle elements.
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

TYPE, EXTENDS(AbstractRefElement_) :: RefTetrahedron_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Tetrahedron4`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the four triangle facets
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the nodes
END TYPE RefTetrahedron_

!----------------------------------------------------------------------------
!                                            RefTetrahedronPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a tetrahedron reference element
!
! This type wraps a pointer to a `RefTetrahedron_`.
! You can build an array of it.

TYPE :: RefTetrahedronPointer_
  CLASS(RefTetrahedron_), POINTER :: ptr => NULL()
  !! pointer to the tetrahedron element, null by default
END TYPE RefTetrahedronPointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the tetrahedron element
!
! This function returns the coordinates of the four nodes.
! The coordinates depend on `baseInterpolation`.
!
! 1. For Lagrange and serendipity interpolation, the tetrahedron is the
!    unit tetrahedron.
!    Its corners are the origin and the three unit points on the axes.
! 2. For hierarchy and orthogonal interpolation, the tetrahedron is the
!    biunit tetrahedron.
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
    CLASS(RefTetrahedron_), INTENT(IN) :: obj
    !! tetrahedron element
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
! date: 25 July 2022
! summary: Returns the name of the tetrahedron element
!
! This function returns the integer element name `Tetrahedron4`.
! You can call it before `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefTetrahedron_), INTENT(IN) :: obj
    !! tetrahedron element
    INTEGER(I4B) :: ans
    !! element name, `Tetrahedron4`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 16 June 2021
! summary: Returns the facet elements of the tetrahedron element
!
! The facets of a tetrahedron are its four faces.
! This routine allocates `ans` with four entries.
! Each entry points to a new `RefTriangle_`.
! Each triangle gets the coordinates of its nodes in `obj`.
! It also gets the space dimension of `obj`.
! If `obj` has `baseContinuity` and `baseInterpolation`, each triangle
! gets them too.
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
    CLASS(RefTetrahedron_), INTENT(IN) :: obj
    !! tetrahedron element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! the four triangle facets, allocated by the routine
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefTetrahedron_Class
