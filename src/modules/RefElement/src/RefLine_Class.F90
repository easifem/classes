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
! summary:         Reference element for point is implemented

MODULE RefLine_Class
USE AbstractRefElement_Class, ONLY: AbstractRefElement_
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
CHARACTER(*), PARAMETER :: modName = "RefLine_Class"
PUBLIC :: RefLine_
PUBLIC :: RefLinePointer_

!----------------------------------------------------------------------------
!                                                                  RefLine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-09
! summary: Reference element for a line
!
! `RefLine_` is the reference element of a line with two nodes.
! The nodes are at -1 and 1 on the x axis.
! The two facets are point elements.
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

TYPE, EXTENDS(AbstractRefElement_) :: RefLine_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetName => refelem_GetName
  !! returns the element type `Line2`
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetElements => &
    & refelem_GetFacetElements
  !! returns the two point facets
  PROCEDURE, PUBLIC, PASS(obj) :: RefCoord => refelem_RefCoord
  !! returns the reference coordinates of the nodes
END TYPE RefLine_

!----------------------------------------------------------------------------
!                                                           RefLinePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-08
! summary: Pointer to a line reference element
!
! This type wraps a pointer to a `RefLine_`.
! You can build an array of it.

TYPE :: RefLinePointer_
  CLASS(RefLine_), POINTER :: ptr => NULL()
  !! pointer to the line element, null by default
END TYPE RefLinePointer_

!----------------------------------------------------------------------------
!                                                         RefCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-09
! summary: Returns the reference coordinates of the line element
!
! This function returns the coordinates of the two nodes.
! The nodes are at -1 and 1 on the x axis.
! The result does not depend on `baseInterpolation` or `baseContinuity`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/RefCoord_test_1.F90)

INTERFACE
 MODULE FUNCTION refelem_RefCoord(obj, baseInterpolation, baseContinuity) &
  & RESULT(ans)
    CLASS(RefLine_), INTENT(IN) :: obj
    !! line element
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
! date: 2022-07-25
! summary: Returns the name of the line element
!
! This function returns the integer element name `Line2`.
! You can call it before `Initiate`.
!
! Examples
!
! - [test 1](|classes|RefElement/examples/GetName_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION refelem_GetName(obj) RESULT(ans)
    CLASS(RefLine_), INTENT(IN) :: obj
    !! line element
    INTEGER(I4B) :: ans
    !! element name, always `Line2`
  END FUNCTION refelem_GetName
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetFacetElements@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-16
! summary: Returns the facet elements of the line element
!
! The facets of a line are its two end points.
! This routine allocates `ans` with two entries.
! Each entry points to a new `RefPoint_`.
! Each point gets the coordinates of its node in `obj`.
! The coordinates have three rows. The unused rows are zero.
! Each point also gets the space dimension of `obj`.
! If `obj` has `baseContinuity` and `baseInterpolation`, each point gets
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
    CLASS(RefLine_), INTENT(IN) :: obj
    !! line element
    TYPE(AbstractRefElementPointer_), ALLOCATABLE :: ans(:)
    !! the two point facets, allocated with size 2
  END SUBROUTINE refelem_GetFacetElements
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RefLine_Class
