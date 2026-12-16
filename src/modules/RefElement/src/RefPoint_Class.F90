! This program is a part of EASIFEM library
! Copyright (C) 2020-2022  Vikas Sharma, Ph.D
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
! summary:         Reference element for point is implemented

MODULE RefPoint_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefPoint_Class"
PUBLIC :: RefPointPointer_
PUBLIC :: RefPoint_

!----------------------------------------------------------------------------
!                                                   RefPoint_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Reference element for a point
!
! `RefPoint_` is the reference element of a point.
! It has one node at the origin and no facets.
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

TYPE, EXTENDS(AbstractRefElement_) :: RefPoint_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Point1`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the facet elements, which are none
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the node
END TYPE RefPoint_

!----------------------------------------------------------------------------
!                                            RefPointPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a point reference element
!
! This type wraps a pointer to a `RefPoint_`.
! You can build an array of it.

TYPE :: RefPointPointer_
  CLASS(RefPoint_), POINTER :: ptr => NULL()
  !! pointer to the point element, null by default
END TYPE RefPointPointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the point element
!
! This function returns the coordinates of the single node.
! The node is at the origin.
! The result does not depend on `baseInterpolation` or `baseContinuity`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/RefCoord_test_1.F90)

INTERFACE
  MODULE FUNCTION refelem_RefCoord(obj, baseInterpolation, baseContinuity) &
    & RESULT(ans)
    CLASS(RefPoint_), INTENT(IN) :: obj
    !! point element
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis interpolation type, not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! basis continuity, not used
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodal coordinates, a `3 x 1` array of zeros
  END FUNCTION refelem_RefCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-25
! summary: Returns the element type of the point element
!
! This function returns the element type code `Point1`.
! It needs no call to `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefPoint_), INTENT(IN) :: obj
    !! point element
    INTEGER(I4B) :: ans
    !! element type code, `Point1`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-16
! summary: Returns the facet elements of the point element
!
! A point has no facets.
! The routine allocates `ans` with size 0.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetFacetElements_test_1.F90)

INTERFACE
  MODULE SUBROUTINE refelem_GetFacetElements(obj, ans)
    CLASS(RefPoint_), INTENT(IN) :: obj
    !! point element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! facet elements, an empty array
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefPoint_Class
