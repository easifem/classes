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

SUBMODULE(InputFile_Class) Methods
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_END
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_EOR
USE Display_Method, ONLY: ToString
USE FortranFile_Class, ONLY: FortranFileBackspace
USE FortranFile_Class, ONLY: FortranFileDeallocate
USE FortranFile_Class, ONLY: FortranFileInitiate
USE FortranFile_Class, ONLY: FortranFileRewind
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdin
USE GlobalData, ONLY: stdout
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxStrLen = 256

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "InputFile_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')

IF (PRESENT(status)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
              'Optional input "STATUS" is being ignored. Value is "OLD".')
IF (PRESENT(access)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
       'Optional input "ACCESS" is being ignored. Value is "SEQUENTIAL".')
IF (PRESENT(form)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
          'Optional input "FORM" is being ignored. Value is "FORMATTED".')
IF (PRESENT(action)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
             'Optional input "ACTION" is being ignored. Value is "READ".')
IF (PRESENT(pad)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                 'Optional input "PAD" is being ignored. Value is "YES".')
IF (PRESENT(position)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
         'Optional input "POSITION" is being ignored. Value is "REWIND".')
IF (PRESENT(recl)) CALL e%RaiseDebug(modName//'::'//myName//' - '// &
          'Optional input "RECL" is being ignored. File is "SEQUENTIAL".')
#endif

!Initialize the input file
CALL FortranFileInitiate( &
  obj=obj, unit=unit, filename=filename, status='OLD', &
  access='SEQUENTIAL', form='FORMATTED', position='REWIND', &
  action='READ', comment=comment, separator=separator, &
  delimiter=delimiter)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                    Rewind
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Rewind
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Rewind()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%probe = ''
obj%lastprobe = ''
CALL FortranFileRewind(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Rewind

!----------------------------------------------------------------------------
!                                                                 Backspace
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Backspace
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Backspace()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL FortranFileBackspace(obj)
obj%probe = obj%lastprobe
!The probe of the line before this one is not known
obj%lastprobe = ''

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Backspace

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif
LOGICAL(LGT) :: isDelete

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%echounit = -1
obj%echostat = .FALSE.
obj%probe = ''
obj%lastprobe = ''
isDelete = .FALSE.
IF (PRESENT(delete)) isDelete = delete
CALL FortranFileDeallocate(obj, isDelete)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                  ReadLine
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadLine
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadLine()"
#endif
CHARACTER(maxStrLen) :: buffer, iomsg
INTEGER(I4B) :: eioerr, ioerr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ioerr = 0
IF (obj%IsOpen() .AND. .NOT. obj%IsEOF()) THEN
  !End of line, end of file and a read error all end the loop
  DO WHILE (ioerr .EQ. 0)
    !Repeatedly read chunks of current input file line into buffer
    READ (UNIT=obj%GetUnitNo(), FMT='(a)', ADVANCE='NO', &
          IOSTAT=ioerr, IOMSG=iomsg) buffer
    IF (ioerr .EQ. IOSTAT_END) THEN
      !End of file
      CALL obj%SetEOFstat(.TRUE.)
    ELSE IF (ioerr .EQ. IOSTAT_EOR) THEN
      !Done reading line. Append last buffer to line.
      line = line//TRIM(buffer)
      obj%lastprobe = obj%probe
      !echounit is -1 until an echo unit is set: nothing to echo to
      IF (obj%echostat .AND. obj%echounit .NE. -1) THEN
        WRITE (UNIT=obj%echounit, FMT='(a)', IOSTAT=eioerr, &
               IOMSG=iomsg) TRIM(line%chars())

#ifdef DEBUG_VER
        IF (eioerr .NE. 0) THEN
          CALL e%RaiseError(modName//'::'//myName//' - '// &
                            '[ERROR] :: Error echoing line to UNIT='// &
                            ToString(obj%echounit)//' (IOSTAT='// &
                            ToString(eioerr)//' IOMSG='// &
                            TRIM(iomsg)//')!')
        END IF
#endif
      END IF
      !An earlier chunk of the line may end with blanks, so trim it all
      line = line%TRIM()
    ELSE IF (ioerr .NE. 0) THEN
      !Error reading line from input file. Discard the partial line.
      line = ''

#ifdef DEBUG_VER
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[ERROR] :: Error reading one line from input '// &
                        'file (IOSTAT='//ToString(ioerr)// &
                        ' IOMSG='//TRIM(iomsg)//')!')
#endif
    ELSE
      !Still reading current line. Append buffer to line
      line = line//buffer
    END IF
  END DO
END IF

!An empty line gives a blank probe, because the assignment pads buffer
buffer = line%chars()
obj%probe = buffer(1:1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadLine

!----------------------------------------------------------------------------
!                                                               SetEchoStat
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetEchoStat
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetEchoStat()"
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
END PROCEDURE obj_SetEchoStat

!----------------------------------------------------------------------------
!                                                               GetEchoStat
!----------------------------------------------------------------------------

!This function is PURE, so it raises no debug messages
MODULE PROCEDURE obj_GetEchoStat
ans = obj%echostat
END PROCEDURE obj_GetEchoStat

!----------------------------------------------------------------------------
!                                                               SetEchoUnit
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetEchoUnit
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetEchoUnit()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')

isok = (unitno .GT. 0) .AND. (unitno .NE. stdin) &
       .AND. (unitno .NE. stdout) .AND. (unitno .NE. stderr)

!OPEN(NEWUNIT=...) gives negative units, never -1. They are valid only
!while they are open.
IF (unitno .LT. -1) INQUIRE (UNIT=unitno, OPENED=isok)

IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ERROR] :: Illegal value for unit number! unitno='// &
                    ToString(unitno))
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
END PROCEDURE obj_SetEchoUnit

!----------------------------------------------------------------------------
!                                                               GetEchoUnit
!----------------------------------------------------------------------------

!This function is PURE, so it raises no debug messages
MODULE PROCEDURE obj_GetEchoUnit
ans = obj%echounit
END PROCEDURE obj_GetEchoUnit

!----------------------------------------------------------------------------
!                                                                  GetProbe
!----------------------------------------------------------------------------

!This function is PURE, so it raises no debug messages
MODULE PROCEDURE obj_GetProbe
ans = obj%probe
END PROCEDURE obj_GetProbe

END SUBMODULE Methods
