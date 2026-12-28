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

work%localCell = obj%mesh%GetLocalElemNumber(globalElement=globalElement, &
                                             islocal=islocal)
work%globalCell = obj%mesh%GetGlobalElemNumber(LocalElement=work%localCell)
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
                               globalElement=globalElement, islocal=islocal)

CALL obj%mesh%GetNodeCoord(nodeCoord=work%xij, nrow=work%xij_nrow, &
                           ncol=work%xij_ncol, globalElement=globalElement, &
                           islocal=islocal)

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
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE WorkDataMethods
