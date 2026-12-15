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

SUBMODULE(mshFormat_Class) Methods
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stdout
USE InputUtility, ONLY: Input
USE MiscUtility, ONLY: Int2Str
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "mshFormat_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_display
INTEGER(I4B) :: I

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "fmt_Display()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

I = Input(Option=unitNo, Default=stdout)
IF (LEN_TRIM(Msg) .NE. 0) THEN
  WRITE (I, "(A)") TRIM(Msg)
END IF
WRITE (I, "(A)") TRIM(obj%meshFormat)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE fmt_display

!----------------------------------------------------------------------------
!                                                                 getVersion
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_getVersion
Ans = obj%version
END PROCEDURE fmt_getVersion

!----------------------------------------------------------------------------
!                                                            getMajorVersion
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_getMajorVersion
Ans = obj%majorVersion
END PROCEDURE fmt_getMajorVersion

!----------------------------------------------------------------------------
!                                                            getMinorVersion
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_getMinorVersion
Ans = obj%minorVersion
END PROCEDURE fmt_getMinorVersion

!----------------------------------------------------------------------------
!                                                                getFileType
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_getFileType
Ans = obj%fileType
END PROCEDURE fmt_getFileType

!----------------------------------------------------------------------------
!                                                                getDataSize
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_getDataSize
Ans = obj%dataSize
END PROCEDURE fmt_getDataSize

!----------------------------------------------------------------------------
!                                                             getMeshFormat
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_getMeshFormat
Ans = obj%meshFormat
END PROCEDURE fmt_getMeshFormat

!----------------------------------------------------------------------------
!                                                              ReadFromFile
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_Read
INTEGER(I4B) :: unitNo, idot
CHARACTER(32) :: version

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "fmt_Read()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

! GotoTag raises the error if the tag is missing
CALL obj%GotoTag(mshFile, error)
IF (error .EQ. 0) THEN
  unitNo = mshFile%getUnitNo()

  ! Read the version as text: the minor version is the integer after the
  ! dot, and a real number cannot hold 4.1 exactly
  READ (unitNo, *) version, obj%fileType, obj%dataSize
  READ (version, *) obj%version
  obj%majorVersion = INT(obj%version)

  obj%minorVersion = 0
  idot = INDEX(version, ".")
  IF (idot .GT. 0 .AND. idot .LT. LEN_TRIM(version)) THEN
    READ (version(idot + 1:), *) obj%minorVersion
  END IF

  obj%meshFormat = TRIM(version)//" "// &
                   TRIM(Int2Str(obj%fileType))//" "// &
                   TRIM(Int2Str(obj%dataSize))
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE fmt_Read

!----------------------------------------------------------------------------
!                                                               WriteToFile
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_Write
! Define internal variables
INTEGER(I4B) :: unitNo
INTEGER(I4B) :: iostat
CHARACTER(1024) :: iomsg

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "fmt_Write()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

unitNo = afile%getUnitNo()

WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) "$MeshFormat"

#ifdef DEBUG_VER
IF (iostat .NE. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    'Error occured in writing format msg = '//TRIM(iomsg))
END IF
#endif

WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) TRIM(obj%meshFormat)

#ifdef DEBUG_VER
IF (iostat .NE. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    'Error occured in writing format msg = '//TRIM(iomsg))
END IF
#endif

WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) "$EndMeshFormat"

#ifdef DEBUG_VER
IF (iostat .NE. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    'Error occured in writing format msg = '//TRIM(iomsg))
END IF

CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE fmt_Write

!----------------------------------------------------------------------------
!                                                                   GotoTag
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_GotoTag
! Define internal variables
INTEGER(I4B) :: IOSTAT, Reopen, unitNo, icr
CHARACTER(100) :: Dummy
LOGICAL(LGT) :: isNotOpen, isNotRead

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "fmt_GotoTag()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

isNotOpen = .NOT. mshFile%isOpen()
isNotRead = .NOT. mshFile%isRead()

IF (isNotOpen .OR. isNotRead) THEN
  error = -1

#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: mshFile is either not opened '// &
                    'or does not have read access!')
#endif

ELSE

  Reopen = 0
  error = 0

#ifndef Darwin_SYSTEM
  CALL mshFile%REWIND()
#endif

  DO
    unitNo = mshFile%GetUnitNo()
    READ (unitNo, "(A)", IOSTAT=IOSTAT) Dummy
    IF (IS_IOSTAT_END(IOSTAT)) THEN
      CALL mshFile%SetEOFStat(.TRUE.)

#ifdef Darwin_SYSTEM
    CALL mshFile%Close()
    CALL mshFile%Open()
#endif

      Reopen = Reopen + 1
    END IF

    ! Remove the carriage return of a file with CRLF line ends
    icr = 0
    IF (IOSTAT .EQ. 0) icr = INDEX(Dummy, ACHAR(13))
    IF (icr .GT. 0) Dummy(icr:) = " "

    IF (IOSTAT .GT. 0 .OR. Reopen .GT. 1) THEN
      error = -2

#ifdef DEBUG_VER
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[INTERNAL ERROR] :: Could not find $MeshFormat!')
#endif

      EXIT
    ELSE IF (TRIM(ADJUSTL(Dummy)) .EQ. '$MeshFormat') THEN
      EXIT
    END IF
  END DO
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif

END PROCEDURE fmt_GotoTag

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE fmt_Finalize
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "fmt_Finalize()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

! Reset each component, so that it also works for an extended type
obj%version = TypemshFormat%version
obj%majorVersion = TypemshFormat%majorVersion
obj%minorVersion = TypemshFormat%minorVersion
obj%fileType = TypemshFormat%fileType
obj%dataSize = TypemshFormat%dataSize
obj%meshFormat = TypemshFormat%meshFormat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE fmt_Finalize

END SUBMODULE Methods
