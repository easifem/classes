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

MODULE FacetData_Class
USE Display_Method, ONLY: Display
USE ElemData_Class, ONLY: BOUNDARY_ELEMENT, DOMAIN_BOUNDARY_ELEMENT, &
                          GHOST_ELEMENT, INTERNAL_ELEMENT
USE GlobalData, ONLY: I4B, LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: FacetData_
PUBLIC :: FacetData_Display
PUBLIC :: FacetData_Display_filter
PUBLIC :: FacetData_Iselement
PUBLIC :: FacetData_GetParam
PUBLIC :: FacetData_SetParam

PUBLIC :: InternalFacetData_
PUBLIC :: InternalFacetData_Display

PUBLIC :: BoundaryFacetData_
PUBLIC :: BoundaryFacetData_Display

!----------------------------------------------------------------------------
!                                                                FacetData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-26
! summary: Data storage for internal facets of mesh

TYPE FacetData_
  INTEGER(I4B) :: masterCellNumber = 0
    !! master cell nubmer
  INTEGER(I4B) :: slaveCellNumber = 0
    !! slave cell number
  INTEGER(I4B) :: masterLocalFacetID = 0
    !! local facet ID in master cell
  INTEGER(I4B) :: slaveLocalFacetID = 0
    !! slave facet ID in slave cell
  INTEGER(I4B) :: elementType = 0
  !! `INTERNAL_ELEMENT`
  !! `BOUNDARY_ELEMENT`
  !! `DOMAIN_BOUNDARY_ELEMENT`
END TYPE FacetData_

!----------------------------------------------------------------------------
!                                                         InternalFacetData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-26
! summary: Data storage for internal facets of mesh

TYPE InternalFacetData_
  INTEGER(I4B) :: masterCellNumber = 0
  !! master cell nubmer
  INTEGER(I4B) :: slaveCellNumber = 0
  !! slave cell number
  INTEGER(I4B) :: masterLocalFacetID = 0
  !! local facet ID in master cell
  INTEGER(I4B) :: slaveLocalFacetID = 0
  !! slave facet ID in slave cell
END TYPE InternalFacetData_

!----------------------------------------------------------------------------
!                                                         BoundaryFacetData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 18 May 2022
! summary: Data storage for Domain facet data
!
!# Introduction
!
! A `domainFacet` element is a boundary element on the boundary of
! the domain. It also lies on the mesh boundary, but it has no
! `slaveCellNumber`.

TYPE BoundaryFacetData_
  INTEGER(I4B) :: masterCellNumber = 0
  INTEGER(I4B) :: masterLocalFacetID = 0
  INTEGER(I4B) :: elementType = 0
END TYPE BoundaryFacetData_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Sets the data of a facet
!
! Sets the components of `obj` that are present in the call.
! Components whose argument is absent keep their values.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FacetData_SetParam_test_1.F90)
!
! See also: [[FacetData_GetParam]]

SUBROUTINE FacetData_SetParam(obj, elementType, masterCellNumber, &
                              slaveCellNumber, masterLocalFacetID, &
                              slaveLocalFacetID)
  CLASS(FacetData_), INTENT(INOUT) :: obj
  !! facet data to update
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: elementType
  !! element type, for example `INTERNAL_ELEMENT`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: masterCellNumber
  !! number of the master cell
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: slaveCellNumber
  !! number of the slave cell
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: masterLocalFacetID
  !! local facet number in the master cell
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: slaveLocalFacetID
  !! local facet number in the slave cell

  IF (PRESENT(elementType)) obj%elementType = elementType
  IF (PRESENT(masterCellNumber)) obj%masterCellNumber = masterCellNumber
  IF (PRESENT(slaveCellNumber)) obj%slaveCellNumber = slaveCellNumber
  IF (PRESENT(masterLocalFacetID)) obj%masterLocalFacetID = masterLocalFacetID
  IF (PRESENT(slaveLocalFacetID)) obj%slaveLocalFacetID = slaveLocalFacetID
END SUBROUTINE FacetData_SetParam

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Gets the data of a facet
!
! Returns the components of `obj` for the arguments that are present.
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FacetData_SetParam_test_1.F90)
!
! See also: [[FacetData_SetParam]]

SUBROUTINE FacetData_GetParam(obj, elementType, masterCellNumber, &
                              slaveCellNumber, masterLocalFacetID, &
                              slaveLocalFacetID)
  CLASS(FacetData_), INTENT(IN) :: obj
  !! facet data
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: elementType
  !! element type, for example `INTERNAL_ELEMENT`
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: masterCellNumber
  !! number of the master cell
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: slaveCellNumber
  !! number of the slave cell
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: masterLocalFacetID
  !! local facet number in the master cell
  INTEGER(I4B), OPTIONAL, INTENT(OUT) :: slaveLocalFacetID
  !! local facet number in the slave cell

  IF (PRESENT(elementType)) elementType = obj%elementType
  IF (PRESENT(masterCellNumber)) masterCellNumber = obj%masterCellNumber
  IF (PRESENT(slaveCellNumber)) slaveCellNumber = obj%slaveCellNumber
  IF (PRESENT(masterLocalFacetID)) masterLocalFacetID = obj%masterLocalFacetID
  IF (PRESENT(slaveLocalFacetID)) slaveLocalFacetID = obj%slaveLocalFacetID
END SUBROUTINE FacetData_GetParam

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Displays the data of a facet
!
! Prints `msg`, then the element type, the master and slave cell numbers
! and the master and slave local facet numbers.
! It prints the element type as a name, for example
! `INTERNAL_FACET_ELEMENT`.
! It prints an unknown type as `UNKNOWN_FACET_ELEMENT`.
!
! See also: [[FacetData_Display_Filter]]

SUBROUTINE FacetData_Display(obj, msg, unitno)
  CLASS(FacetData_), INTENT(IN) :: obj
  !! facet data
  CHARACTER(*), INTENT(IN) :: msg
  !! title printed first
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output; default is the standard output

  CALL Display(TRIM(msg), unitno=unitno)

  SELECT CASE (obj%elementType)
  CASE (INTERNAL_ELEMENT)
    CALL Display("elementType: INTERNAL_FACET_ELEMENT", unitno=unitno)
  CASE (BOUNDARY_ELEMENT)
    CALL Display("elementType: BOUNDARY_FACET_ELEMENT", unitno=unitno)
  CASE (DOMAIN_BOUNDARY_ELEMENT)
    CALL Display("elementType: DOMAIN_FACET_ELEMENT", unitno=unitno)
  CASE DEFAULT
    CALL Display("elementType: UNKNOWN_FACET_ELEMENT", unitno=unitno)
  END SELECT

  CALL Display(obj%masterCellNumber, msg="masterCellNumber: ", &
    & unitno = unitno)
  CALL Display(obj%slaveCellNumber, msg="slaveCellNumber: ", &
    & unitno = unitno)
  CALL Display(obj%masterlocalFacetID, msg="masterlocalFacetID: ", &
    & unitno = unitno)
  CALL Display(obj%slavelocalFacetID, msg="slavelocalFacetID: ", &
    & unitno = unitno)

END SUBROUTINE FacetData_Display

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Displays the data of a facet when the filter is valid
!
! Calls [[FacetData_Display]] when `filter` is `INTERNAL_ELEMENT`,
! `BOUNDARY_ELEMENT` or `DOMAIN_BOUNDARY_ELEMENT`.
! For any other `filter`, it prints nothing.
!
! @note
! The routine does not compare `filter` with the element type of `obj`.
! Use [[FacetData_Iselement]] for that check.
! @endnote
!
! See also: [[FacetData_Display]], [[FacetData_Iselement]]

SUBROUTINE FacetData_Display_Filter(obj, filter, msg, unitno)
  CLASS(FacetData_), INTENT(IN) :: obj
  !! facet data
  INTEGER(I4B), INTENT(IN) :: filter
  !! element type: `INTERNAL_ELEMENT`, `BOUNDARY_ELEMENT` or
  !! `DOMAIN_BOUNDARY_ELEMENT`
  CHARACTER(*), INTENT(IN) :: msg
  !! title printed first
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output; default is the standard output

  SELECT CASE (filter)
  CASE (INTERNAL_ELEMENT)
    CALL FacetData_Display(obj, msg, unitno)
  CASE (BOUNDARY_ELEMENT)
    CALL FacetData_Display(obj, msg, unitno)
  CASE (DOMAIN_BOUNDARY_ELEMENT)
    CALL FacetData_Display(obj, msg, unitno)
  END SELECT

END SUBROUTINE FacetData_Display_Filter

!----------------------------------------------------------------------------
!                                                       IsElement@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-14
! summary: Checks the element type of a facet
!
! Returns `.TRUE.` when the element type of `obj` equals `filter`.
! The function is elemental, so `obj` can be an array.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `obj%elementType` equals `filter`
!
! Examples
!
! - [test 1](|classes|AbstractMesh/examples/FacetData_SetParam_test_1.F90)

PURE ELEMENTAL FUNCTION FacetData_Iselement(obj, filter) RESULT(ans)
  CLASS(FacetData_), INTENT(IN) :: obj
  !! facet data
  INTEGER(I4B), INTENT(IN) :: filter
  !! element type, for example `INTERNAL_ELEMENT`
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if the element type of `obj` is `filter`
  ans = obj%elementType .EQ. filter
END FUNCTION FacetData_Iselement

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-13
! summary: Displays the data of an internal facet
!
! Prints `msg`, then the element type `INTERNAL_ELEMENT`, the master and
! slave cell numbers and the master and slave local facet numbers.

SUBROUTINE InternalFacetData_Display(obj, msg, unitno)
  CLASS(InternalFacetData_), INTENT(IN) :: obj
  !! internal facet data
  CHARACTER(*), INTENT(IN) :: msg
  !! title printed first
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output; default is the standard output

  CALL Display(TRIM(msg), unitno=unitno)
  CALL Display("elementType: INTERNAL_ELEMENT", unitno=unitno)
  CALL Display(obj%masterCellNumber, msg="masterCellNumber: ", &
    & unitno = unitno)
  CALL Display(obj%slaveCellNumber, msg="slaveCellNumber: ", &
    & unitno = unitno)
  CALL Display(obj%masterlocalFacetID, msg="masterlocalFacetID: ", &
    & unitno = unitno)
  CALL Display(obj%slavelocalFacetID, msg="slavelocalFacetID: ", &
    & unitno = unitno)
END SUBROUTINE InternalFacetData_Display

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-13
! summary: Displays the data of a boundary facet
!
! Prints `msg`, then the element type, the master cell number and the
! master local facet number.
! It prints the element type as `INTERNAL_ELEMENT`, `BOUNDARY_ELEMENT`
! or `DOMAIN_BOUNDARY_ELEMENT`.
! For any other type, it prints no element type line.

SUBROUTINE BoundaryFacetData_Display(obj, msg, unitno)
  CLASS(BoundaryFacetData_), INTENT(IN) :: obj
  !! boundary facet data
  CHARACTER(*), INTENT(IN) :: msg
  !! title printed first
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  !! unit number of the output; default is the standard output

  CALL Display(TRIM(msg), unitno=unitno)
  SELECT CASE (obj%elementType)
  CASE (INTERNAL_ELEMENT)
    CALL Display("elementType: INTERNAL_ELEMENT", unitno=unitno)
  CASE (BOUNDARY_ELEMENT)
    CALL Display("elementType: BOUNDARY_ELEMENT", unitno=unitno)
  CASE (DOMAIN_BOUNDARY_ELEMENT)
    CALL Display("elementType: DOMAIN_BOUNDARY_ELEMENT", unitno=unitno)
  END SELECT
  CALL Display(obj%masterCellNumber, msg="masterCellNumber: ", &
    & unitno = unitno)
  CALL Display(obj%masterLocalFacetID, msg="masterlocalFacetID: ", &
    & unitno = unitno)
END SUBROUTINE BoundaryFacetData_Display

END MODULE FacetData_Class
