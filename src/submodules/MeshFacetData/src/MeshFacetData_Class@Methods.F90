! This program is a part of EASIFEM library
! Copyright (C) (Since 2000)  Vikas Sharma, Ph.D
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
SUBMODULE(MeshFacetData_Class) Methods
USE Display_Method, ONLY: Display
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "MeshFacetData_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Deallocate1()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  obj%masterMesh = 0
  obj%slaveMesh = 0
  IF (ALLOCATED(obj%masterCellNumber)) DEALLOCATE (obj%masterCellNumber)
  IF (ALLOCATED(obj%slaveCellNumber)) DEALLOCATE (obj%slaveCellNumber)
  IF (ALLOCATED(obj%masterLocalFacetID)) DEALLOCATE (obj%masterLocalFacetID)
  IF (ALLOCATED(obj%slaveLocalFacetID)) DEALLOCATE (obj%slaveLocalFacetID)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Deallocate1

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Final()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                    MeshFacetDataDeallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Deallocate2()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the finalizer frees each element
  IF (ALLOCATED(obj)) DEALLOCATE (obj)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Deallocate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL Reallocate(obj%masterCellNumber, n)
  CALL Reallocate(obj%slaveCellNumber, n)
  CALL Reallocate(obj%masterLocalFacetID, n)
  CALL Reallocate(obj%slaveLocalFacetID, n)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                isInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_isInitiated
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_isInitiated()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = ALLOCATED(obj%masterCellNumber)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_isInitiated

!----------------------------------------------------------------------------
!                                                                       Size
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Size
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Size()"
#endif
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = 0
  isok = ALLOCATED(obj%masterCellNumber)
  IF (isok) ans = SIZE(obj%masterCellNumber)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Size

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL Display(msg, unitno=unitno)
  CALL Display(obj%masterMesh, "masterMesh: ", unitno=unitno)
  CALL Display(obj%slaveMesh, "slaveMesh: ", unitno=unitno)

  isok = ALLOCATED(obj%masterCellNumber)
  CALL Display(isok, "masterCellNumber Allocated: ", unitno=unitno)
  IF (isok) THEN
    CALL Display(obj%masterCellNumber, msg="masterCellNumber: ", &
                 unitno=unitno)
  END IF

  isok = ALLOCATED(obj%masterLocalFacetID)
  CALL Display(isok, "masterLocalFacetID Allocated: ", unitno=unitno)
  IF (isok) THEN
    CALL Display(obj%masterLocalFacetID, msg="masterLocalFacetID: ", &
                 unitno=unitno)
  END IF

  isok = ALLOCATED(obj%slaveCellNumber)
  CALL Display(isok, "slaveCellNumber Allocated: ", unitno=unitno)
  IF (isok) THEN
    CALL Display(obj%slaveCellNumber, msg="slaveCellNumber: ", &
                 unitno=unitno)
  END IF

  isok = ALLOCATED(obj%slaveLocalFacetID)
  CALL Display(isok, "slaveLocalFacetID Allocated: ", unitno=unitno)
  IF (isok) THEN
    CALL Display(obj%slaveLocalFacetID, msg="slaveLocalFacetID: ", &
                 unitno=unitno)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
