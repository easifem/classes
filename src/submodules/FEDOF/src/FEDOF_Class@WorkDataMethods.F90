! This program is a part of EASIFEM library
!) Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill the work data types of base for one cell or face

SUBMODULE(FEDOF_Class) WorkDataMethods
USE ElemshapeData_Method, ONLY: GetSumEffectiveWeight
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "FEDOF_Class@WorkDataMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                          GetCellFEWorkData_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCellFEWorkData_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCellFEWorkData_()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(work%isInit, myName, "work is not initiated.")
#endif

CALL SetCellFEWorkDataCommon(obj=obj, geofedof=geofedof, work=work, &
                             feptr=feptr, geofeptr=geofeptr, &
                             globalElement=globalElement, islocal=islocal)

CALL feptr%GetGlobalElemShapeData2(geofeptr=geofeptr, elemsd=work%elemsd, &
                                   geoelemsd=work%geoElemsd, &
                                   xij=work%xij(1:work%xij_nrow, &
                                                1:work%xij_ncol), &
                                   quad=work%quad)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetCellFEWorkData_

!----------------------------------------------------------------------------
!                                                          GetFaceFEWorkData_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFaceFEWorkData_
INTEGER(I4B) :: faceOrient(3, 6), nrow, ncol
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFaceFEWorkData_()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(work%isInit, myName, "work is not initiated.")
#endif

CALL SetCellFEWorkDataCommon(obj=obj, geofedof=geofedof, &
                             work=work%CellFEWorkData_, &
                             feptr=feptr, geofeptr=geofeptr, &
                             globalElement=globalElement, islocal=islocal)

work%localFace = localFaceNumber
work%cellMeasure = cellMeasure

! Orientation code of each face of the cell, one column per face
CALL obj%mesh%GetFaceOrientation(ans=faceOrient, nrow=nrow, ncol=ncol, &
                                 globalElement=globalElement, &
                                 islocal=islocal)

#ifdef DEBUG_VER
CALL AssertError2(math%one_i, localFaceNumber, myName, &
                  "localFaceNumber is out of range, a=1, b=localFaceNumber,")
#endif

#ifdef DEBUG_VER
CALL AssertError2(localFaceNumber, ncol, myName, &
                  "localFaceNumber is out of range,a=localFaceNumber,b=ncol,")
#endif

work%faceOrient_tsize = nrow
work%faceOrient = 0
work%faceOrient(1:nrow) = faceOrient(1:nrow, localFaceNumber)

CALL feptr%GetGlobalFacetElemShapeData2( &
  geofeptr=geofeptr, elemsd=work%elemsd, facetElemsd=work%facetElemsd, &
  geoElemsd=work%geoElemsd, geoFacetElemsd=work%geoFacetElemsd, &
  localFaceNumber=localFaceNumber, quad=work%quad, &
  facetQuad=work%facetQuad, &
  xij=work%xij(1:work%xij_nrow, 1:work%xij_ncol))

work%faceMeasure = GetSumEffectiveWeight(work%facetElemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFaceFEWorkData_

!----------------------------------------------------------------------------
!                                                    SetCellFEWorkDataCommon
!----------------------------------------------------------------------------

! Fill everything in CellFEWorkData_ except quad, elemsd and geoElemsd

SUBROUTINE SetCellFEWorkDataCommon(obj, geofedof, work, feptr, geofeptr, &
                                   globalElement, islocal)
  CLASS(FEDOF_), INTENT(INOUT) :: obj
  CLASS(FEDOF_), INTENT(INOUT) :: geofedof
  TYPE(CellFEWorkData_), INTENT(INOUT) :: work
  CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: feptr
  CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: geofeptr
  INTEGER(I4B), INTENT(IN) :: globalElement
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetCellFEWorkDataCommon()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  work%localCell = obj%mesh%GetLocalElemNumber( &
                   globalElement=globalElement, islocal=islocal)
  work%globalCell = obj%mesh%GetGlobalElemNumber( &
                    LocalElement=work%localCell)
  work%elemTopo = obj%mesh%GetElemTopology(globalElement=globalElement, &
                                           islocal=islocal)

  CALL obj%GetCellOrder(ans=work%order, tsize=work%order_tsize, &
                        globalElement=globalElement, islocal=islocal)

  CALL obj%SetFE(globalElement=globalElement, islocal=islocal)
  feptr => obj%GetFEPointer(globalElement=globalElement, islocal=islocal)

  CALL geofedof%SetFE(globalElement=globalElement, islocal=islocal)
  geofeptr => geofedof%GetFEPointer(globalElement=globalElement, &
                                    islocal=islocal)

  CALL obj%GetConnectivity_(ans=work%fecon, tsize=work%fecon_tsize, &
                            opt="A", globalElement=globalElement, &
                            islocal=islocal)
  CALL geofedof%GetConnectivity_(ans=work%geofecon, &
                                 tsize=work%geofecon_tsize, opt="A", &
                                 globalElement=globalElement, &
                                 islocal=islocal)

  CALL obj%mesh%GetNodeCoord(nodeCoord=work%xij, nrow=work%xij_nrow, &
                             ncol=work%xij_ncol, &
                             globalElement=globalElement, islocal=islocal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SetCellFEWorkDataCommon

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE WorkDataMethods
