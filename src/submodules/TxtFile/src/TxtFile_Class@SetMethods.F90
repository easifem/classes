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

SUBMODULE(TxtFile_Class) SetMethods
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TxtFile_Class@SetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               setEchoStat
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_setEchoStat
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "txt_setEchoStat()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  obj%echostat = bool

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END PROCEDURE txt_setEchoStat

!----------------------------------------------------------------------------
!                                                               setEchoUnit
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_setEchoUnit
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "txt_setEchoUnit()"
  LOGICAL :: isok

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')

  ! -1 means no echo unit. Any other unit must be connected; the units
  ! from OPEN(NEWUNIT=) are negative.
  isok = unitno .EQ. -1
  IF (.NOT. isok) THEN
    INQUIRE (UNIT=unitno, OPENED=isok)
    isok = isok .AND. (unitno .NE. stdout) .AND. (unitno .NE. stderr)
  END IF

  IF (.NOT. isok) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'Illegal unit number '//tostring(unitno)// &
                      '. It must be open, and not stdout or stderr.')
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
#endif

  obj%echounit = unitno

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END PROCEDURE txt_setEchoUnit

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE SetMethods
