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
USE ElemshapeData_Method, ONLY: GetInterpolation_
USE ElemshapeData_Method, ONLY: GetSumEffectiveWeight
USE QuadraturePoint_Method, ONLY: QuadraturePointInitiate => Initiate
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

CALL SetFaceFEWorkDataCommon(obj=obj, geofedof=geofedof, work=work, &
                             feptr=feptr, geofeptr=geofeptr, &
                             globalElement=globalElement, &
                             localFaceNumber=localFaceNumber, &
                             cellMeasure=cellMeasure, islocal=islocal)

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
!                                                          GetJumpFEWorkData_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetJumpFEWorkData_
INTEGER(I4B) :: masterCell, slaveCell, masterFace, slaveFace, nm, ns, &
                nips, nrow, ncol
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetJumpFEWorkData_()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(work%isInit, myName, "work is not initiated.")
#endif

work%facetElement = facetElement

masterCell = obj%mesh%GetMasterCellNumber(facetElement=facetElement)
slaveCell = obj%mesh%GetSlaveCellNumber(facetElement=facetElement)
masterFace = obj%mesh%GetLocalFacetID(facetElement=facetElement, &
                                      isMaster=math%yes)
slaveFace = obj%mesh%GetLocalFacetID(facetElement=facetElement, &
                                     isMaster=math%no)

! Master: quadrature points, weights, Jacobian and normal of the face
CALL obj%GetFaceFEWorkData_(geofedof=geofedof, work=work%master, &
                            feptr=feptr, geofeptr=geofeptr, &
                            globalElement=masterCell, &
                            localFaceNumber=masterFace, &
                            cellMeasure=masterCellMeasure, &
                            islocal=math%no)

! Slave: cell data, FE pointers and face orientation, no shape data yet
CALL SetFaceFEWorkDataCommon(obj=obj, geofedof=geofedof, work=work%slave, &
                             feptr=feptr, geofeptr=geofeptr, &
                             globalElement=slaveCell, &
                             localFaceNumber=slaveFace, &
                             cellMeasure=slaveCellMeasure, &
                             islocal=math%no)
work%slave%faceMeasure = work%master%faceMeasure

! Slave quadrature points: the points of the master in the reference
! coordinates of the slave cell, with the weights of the master
SELECT CASE (work%slavePointMethod)
CASE (1)
#ifdef DEBUG_VER
  CALL AssertError1(PRESENT(x) .AND. PRESENT(xi), myName, &
                    "x and xi are needed when slavePointMethod is 1.")
#endif

  nips = work%master%elemsd%nips

  ! Physical points of the master
  CALL GetInterpolation_( &
    obj=work%master%geoElemsd, ans=x, &
    val=work%master%xij(1:work%master%xij_nrow, 1:work%master%xij_ncol), &
    nrow=nrow, ncol=ncol)

  ! Inverse of the geometry map of the slave cell; slave%geoElemsd is
  ! work space here
  CALL geofeptr%GetLocalCoordFromGlobalCoord( &
    xij=work%slave%xij(1:work%slave%xij_nrow, 1:work%slave%xij_ncol), &
    x=x(1:nrow, 1:ncol), xi=xi, nrow=nrow, ncol=ncol, &
    quad=work%slave%quad, elemsd=work%slave%geoElemsd)

  ! The last row holds the weights of the master
  xi(nrow + 1, 1:nips) = work%master%elemsd%ws(1:nips)
  CALL QuadraturePointInitiate(obj=work%slave%quad, &
                               points=xi(1:nrow + 1, 1:nips))

CASE (2)
  CALL feptr%GetSlaveFacetQuadraturePoints( &
    quad=work%slave%quad, facetQuad=work%master%facetQuad, &
    localFaceNumber=slaveFace, &
    masterFaceOrient=work%master%faceOrient( &
    1:work%master%faceOrient_tsize), &
    slaveFaceOrient=work%slave%faceOrient(1:work%slave%faceOrient_tsize))

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "slavePointMethod must be 1 or 2.")
#endif
END SELECT

! Slave shape data at the points of the master
CALL feptr%GetGlobalElemShapeData2( &
  geofeptr=geofeptr, elemsd=work%slave%elemsd, &
  geoelemsd=work%slave%geoElemsd, &
  xij=work%slave%xij(1:work%slave%xij_nrow, 1:work%slave%xij_ncol), &
  quad=work%slave%quad, doNotInitQuad=math%yes)

#ifdef DEBUG_VER
CALL AssertError1(work%slave%elemsd%nips .EQ. work%master%elemsd%nips, &
                  myName, "master and slave have different face points.")
#endif

! Connectivity of the face: master, then slave
nm = work%master%fecon_tsize
ns = work%slave%fecon_tsize
work%fecon_tsize = nm + ns
work%fecon(1:nm) = work%master%fecon(1:nm)
work%fecon(nm + 1:nm + ns) = work%slave%fecon(1:ns)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetJumpFEWorkData_

!----------------------------------------------------------------------------
!                                                    SetFaceFEWorkDataCommon
!----------------------------------------------------------------------------

! Fill everything in FaceFEWorkData_ except quad, facetQuad, faceMeasure
! and the shape data

SUBROUTINE SetFaceFEWorkDataCommon(obj, geofedof, work, feptr, geofeptr, &
                                   globalElement, localFaceNumber, &
                                   cellMeasure, islocal)
  CLASS(FEDOF_), INTENT(INOUT) :: obj
  CLASS(FEDOF_), INTENT(INOUT) :: geofedof
  TYPE(FaceFEWorkData_), INTENT(INOUT) :: work
  CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: feptr
  CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: geofeptr
  INTEGER(I4B), INTENT(IN) :: globalElement
  INTEGER(I4B), INTENT(IN) :: localFaceNumber
  REAL(DFP), INTENT(IN) :: cellMeasure
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal

  INTEGER(I4B) :: faceOrient(3, 6), nrow, ncol
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetFaceFEWorkDataCommon()"
#endif

  CALL SetCellFEWorkDataCommon(obj=obj, geofedof=geofedof, &
                               work=work%CellFEWorkData_, feptr=feptr, &
                               geofeptr=geofeptr, &
                               globalElement=globalElement, islocal=islocal)

  work%localFace = localFaceNumber
  work%cellMeasure = cellMeasure

  ! Orientation code of each face of the cell, one column per face
  CALL obj%mesh%GetFaceOrientation(ans=faceOrient, nrow=nrow, ncol=ncol, &
                                   globalElement=globalElement, &
                                   islocal=islocal)

#ifdef DEBUG_VER
  CALL AssertError1(localFaceNumber .GE. 1 .AND. &
                    localFaceNumber .LE. ncol, myName, &
                    "localFaceNumber is out of range.")
#endif

  work%faceOrient_tsize = nrow
  work%faceOrient = 0
  work%faceOrient(1:nrow) = faceOrient(1:nrow, localFaceNumber)
END SUBROUTINE SetFaceFEWorkDataCommon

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
