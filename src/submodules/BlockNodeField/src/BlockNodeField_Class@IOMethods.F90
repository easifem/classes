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

SUBMODULE(BlockNodeField_Class) IOMethods
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldReadFEDOFFromToml
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldReadOptsFromToml
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "BlockNodeField_Class@IOMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

TYPE(FEDOFPointer_) :: fedofs(1), geofedofs(1)
TYPE(TimeFEDOFPointer_) :: timefedofs(1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractNodeFieldReadFEDOFFromToml( &
  table=table, fedof=fedof, geofedof=geofedof, timefedof=timefedof, &
  dom=dom)

fedofs(1)%ptr => fedof
geofedofs(1)%ptr => geofedof

IF (PRESENT(timefedof)) THEN
  SELECT TYPE (timefedof)
  TYPE IS (TimeFEDOF_)
    timefedofs(1)%ptr => timefedof
  END SELECT
  CALL InitiateFromToml(obj=obj, table=table, fedof=fedofs, &
                        geofedof=geofedofs, timefedof=timefedofs)
ELSE
  CALL InitiateFromToml(obj=obj, table=table, fedof=fedofs, &
                        geofedof=geofedofs)
END IF

NULLIFY (fedofs(1)%ptr, geofedofs(1)%ptr, timefedofs(1)%ptr)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractNodeFieldReadFEDOFFromToml( &
  table=table, fedof=fedof, geofedof=geofedof, timefedof=timefedof, &
  dom=dom)

CALL InitiateFromToml(obj=obj, table=table, fedof=fedof, &
                      geofedof=geofedof, timefedof=timefedof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml3

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml5()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractNodeFieldReadFEDOFFromToml( &
  table=table, fedof=fedof, geofedof=geofedof, timefedof=timefedof, &
  dom=dom)

CALL InitiateFromToml(obj=obj, table=table, fedof=fedof, &
                      geofedof=geofedof, timefedof=timefedof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml5

!----------------------------------------------------------------------------
!                                                            InitiateFromToml
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read the options from the table and initiate the block field
!
! The FEDOFs are already initiated. The lists have one entry for all
! variables, or one entry for each variable.

SUBROUTINE InitiateFromToml(obj, table, fedof, geofedof, timefedof)
  CLASS(BlockNodeField_), INTENT(INOUT) :: obj
  !! block node field
  TYPE(toml_table), INTENT(INOUT) :: table
  !! toml table of the field
  TYPE(FEDOFPointer_), INTENT(IN) :: fedof(:), geofedof(:)
  !! FEDOF of the variables and of their geometry
  TYPE(TimeFEDOFPointer_), OPTIONAL, INTENT(IN) :: timefedof(:)
  !! time FEDOF of the variables
  !! It sets the number of time components

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateFromToml()"
#endif

  CHARACTER(:), ALLOCATABLE :: name, engine
  CHARACTER(1), ALLOCATABLE :: names(:)
  TYPE(String), ALLOCATABLE :: physicalVarNames(:)
  INTEGER(I4B), ALLOCATABLE :: spaceCompo(:), timeCompo(:), tNodes(:)
  INTEGER(I4B) :: fieldType, tvar, ii, jj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL AbstractNodeFieldReadOptsFromToml( &
    table=table, name=name, engine=engine, fieldType=fieldType, &
    physicalVarNames=physicalVarNames, spaceCompo=spaceCompo, &
    timeCompo=timeCompo)

  tvar = SIZE(physicalVarNames)
  ALLOCATE (names(tvar), tNodes(tvar))

  DO ii = 1, tvar
    names(ii) = physicalVarNames(ii)%chars()
    jj = MIN(ii, SIZE(fedof))
    tNodes(ii) = fedof(jj)%ptr%GetTotalDOF()
  END DO

  IF (PRESENT(timefedof)) THEN
    DO ii = 1, tvar
      jj = MIN(ii, SIZE(timefedof))
      timeCompo(ii) = timefedof(jj)%ptr%GetTotalDOF()
    END DO
  END IF

  CALL obj%Initiate( &
    name=name, engine=engine, fieldType=fieldType, &
    storageFMT=TypeFieldOpt%storageFormatDOF, spaceCompo=spaceCompo, &
    timeCompo=timeCompo, tPhysicalVarNames=tvar, physicalVarNames=names, &
    tNodes=tNodes, tSize=SUM(tNodes * spaceCompo * timeCompo), &
    fedof=fedof, geofedof=geofedof, timefedof=timefedof)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE InitiateFromToml

!----------------------------------------------------------------------------
!                                                                    Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
                  '[INTERNAL ERROR] :: This routine is under construction!')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                                 Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//'::'//myName//' - '// &
                  '[WIP ERROR] :: This routine is under development')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                            Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE IOMethods
