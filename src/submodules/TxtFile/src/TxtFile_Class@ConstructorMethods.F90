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

SUBMODULE(TxtFile_Class) ConstructorMethods
USE FortranFile_Class, ONLY: FortranFileDeallocate
USE FortranFile_Class, ONLY: FortranFileInitiate

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TxtFile_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')

IF (PRESENT(access)) CALL e%RaiseDebug(modName//'::'//myName// &
        ' - Optional input "ACCESS" is being ignored. Value is "SEQUENTIAL".')

IF (PRESENT(form)) CALL e%RaiseDebug(modName//'::'//myName// &
           ' - Optional input "FORM" is being ignored. Value is "FORMATTED".')

IF (PRESENT(pad)) CALL e%RaiseDebug(modName//'::'//myName// &
                  ' - Optional input "PAD" is being ignored. Value is "YES".')

IF (PRESENT(position)) CALL e%RaiseDebug(modName//'::'//myName// &
            ' - Optional input "POSITION" is being ignored. Value is "ASIS".')

IF (PRESENT(recl)) CALL e%RaiseDebug(modName//'::'//myName// &
           ' - Optional input "RECL" is being ignored. File is "SEQUENTIAL".')
#endif

CALL FortranFileInitiate(obj=obj, unit=unit, filename=filename, &
                         status=status, access='SEQUENTIAL', &
                         form='FORMATTED', position='ASIS', &
                         action=action, comment=comment, &
                         separator=separator, delimiter=delimiter)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_Initiate

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_Deallocate()"
#endif
LOGICAL(LGT) :: bool

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%echounit = -1
obj%echostat = .FALSE.
bool = .FALSE.
IF (PRESENT(Delete)) bool = Delete
CALL FortranFileDeallocate(obj, bool)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_Deallocate

!----------------------------------------------------------------------------
!                                                                 Final
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_Final

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods
