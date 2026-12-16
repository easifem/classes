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
! summary:         Reference element for quadrangle

MODULE RefQuadrangle_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefQuadrangle_Class"
PUBLIC :: RefQuadrangle_
PUBLIC :: RefQuadranglePointer_

!----------------------------------------------------------------------------
!                                                   RefQuadrangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Reference element for a quadrangle
!
! `RefQuadrangle_` is the reference element of a quadrangle with four
! nodes.
! The four facets are line elements.
! It extends `AbstractRefElement_` and adds no components.
! It implements the three deferred methods.
!
! Call `Initiate` before you use the other methods.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)
! - [test 2](|classes|RefElement/examples/RefCoord_test_1.F90)

TYPE, EXTENDS(AbstractRefElement_) :: RefQuadrangle_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Quadrangle4`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the four line facets
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the nodes
END TYPE RefQuadrangle_

!----------------------------------------------------------------------------
!                                            RefQuadranglePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a quadrangle reference element
!
! This type wraps a pointer to a `RefQuadrangle_`.
! You can build an array of it.

TYPE :: RefQuadranglePointer_
  CLASS(RefQuadrangle_), POINTER :: ptr => NULL()
  !! pointer to the quadrangle element, null by default
END TYPE RefQuadranglePointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the quadrangle element
!
! This function returns the coordinates of the four nodes.
! The quadrangle is the biunit square with corners at -1 and 1.
! The result does not depend on `baseInterpolation` or `baseContinuity`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/RefCoord_test_1.F90)

INTERFACE
  MODULE FUNCTION refelem_RefCoord(obj, baseInterpolation, baseContinuity) &
     & RESULT(ans)
    CLASS(RefQuadrangle_), INTENT(IN) :: obj
    !! quadrangle element
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis interpolation type, not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! basis continuity, not used
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodal coordinates, one column per node, x in the first row
  END FUNCTION refelem_RefCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 25 July 2022
! summary: Returns the name of the quadrangle element
!
! This function returns the integer element name `Quadrangle4`.
! You can call it before `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefQuadrangle_), INTENT(IN) :: obj
    !! quadrangle element
    INTEGER(I4B) :: ans
    !! element name, `Quadrangle4`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 16 June 2021
! summary: Returns the facet elements of the quadrangle element
!
! The facets of a quadrangle are its four edges.
! This routine allocates `ans` with four entries.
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
! - [test 4](|classes|RefElement/examples/GetFacetElements_test_4.F90)
!   for elements initiated from `xij`
!
! See also: [[refelem_InitiateFacetElements]]

INTERFACE
  MODULE SUBROUTINE refelem_GetFacetElements(obj, ans)
    CLASS(RefQuadrangle_), INTENT(IN) :: obj
    !! quadrangle element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! the four line facets, allocated by the routine
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefQuadrangle_Class
