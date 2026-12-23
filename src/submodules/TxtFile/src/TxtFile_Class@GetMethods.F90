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

SUBMODULE(TxtFile_Class) GetMethods

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TxtFile_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               getEchoStat
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEchoStat
ans = obj%echostat
END PROCEDURE obj_GetEchoStat

!----------------------------------------------------------------------------
!                                                               getEchoUnit
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEchoUnit
ans = obj%echounit
END PROCEDURE obj_GetEchoUnit

!----------------------------------------------------------------------------
!                                                            GetTotalRecords
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalRecords
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalRecords()"
#endif
TYPE(String) :: aline
INTEGER(I4B) :: iostat
LOGICAL(LGT) :: isok, notok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = 0
notok = .NOT. obj%IsInitiated() .OR. .NOT. obj%IsOpen() .OR. &
        .NOT. obj%IsRead()

IF (notok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL obj%REWIND()

readLoop: DO

  CALL obj%ReadLine(val=aline, iostat=iostat)

  IF (obj%IsEOF() .OR. iostat .GT. 0) EXIT readLoop

  isok = obj%IsValidRecord(aline=aline, ignoreBlank=ignoreBlank, &
                     ignoreComment=ignoreComment, commentSymbol=commentSymbol)

  IF (isok) ans = ans + 1

  aline = ""

END DO readLoop

CALL obj%REWIND()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetTotalRecords

!----------------------------------------------------------------------------
!                                                             GetTotalData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalData()"
#endif
TYPE(String) :: aline
INTEGER(I4B) :: iostat, totalTokens
LOGICAL(LGT) :: isok, notok, ignoreComment0, ignoreBlank0
TYPE(String), ALLOCATABLE :: tokens(:)
CHARACTER(:), ALLOCATABLE :: sep0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

notok = .NOT. obj%IsInitiated() .OR. .NOT. obj%IsOpen() .OR. &
        .NOT. obj%IsRead()

ans = 0

IF (notok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

sep0 = obj%separator
IF (PRESENT(separator)) sep0 = separator

! Comment and blank lines hold no data, so skip them by default
ignoreComment0 = .TRUE.
IF (PRESENT(ignoreComment)) ignoreComment0 = ignoreComment
ignoreBlank0 = .TRUE.
IF (PRESENT(ignoreBlank)) ignoreBlank0 = ignoreBlank

CALL obj%REWIND()

readLoop: DO

  CALL obj%ReadLine(val=aline, iostat=iostat)

  IF (obj%IsEOF() .OR. iostat .GT. 0) EXIT readLoop

  isok = obj%IsValidRecord(aline=aline, &
                           ignoreBlank=ignoreBlank0, &
                           ignoreComment=ignoreComment0, &
                           commentSymbol=commentSymbol)

  IF (isok) THEN
    CALL aline%Split(tokens=tokens, sep=sep0)
    totalTokens = SIZE(tokens)
    ans = ans + totalTokens
  END IF

  aline = ""

END DO readLoop

CALL obj%REWIND()

IF (ALLOCATED(tokens)) DEALLOCATE (tokens)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetTotalData

!----------------------------------------------------------------------------
!                                                         GetTotalDataBounds
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalDataBounds
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalDataBounds()"
#endif
TYPE(String) :: aline
INTEGER(I4B) :: iostat, totalTokens
LOGICAL(LGT) :: isok, notok, ignoreComment0, ignoreBlank0
TYPE(String), ALLOCATABLE :: tokens(:)
CHARACTER(:), ALLOCATABLE :: sep0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

notok = .NOT. obj%IsInitiated() .OR. .NOT. obj%IsOpen() .OR. &
        .NOT. obj%IsRead()

ans = 0

IF (notok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

sep0 = obj%separator
IF (PRESENT(separator)) sep0 = separator

! Comment and blank lines hold no data, so skip them by default
ignoreComment0 = .TRUE.
IF (PRESENT(ignoreComment)) ignoreComment0 = ignoreComment
ignoreBlank0 = .TRUE.
IF (PRESENT(ignoreBlank)) ignoreBlank0 = ignoreBlank

CALL obj%REWIND()

readLoop: DO

  CALL obj%ReadLine(val=aline, iostat=iostat)

  IF (obj%IsEOF() .OR. iostat .GT. 0) EXIT readLoop

  isok = obj%IsValidRecord(aline=aline, &
                           ignoreBlank=ignoreBlank0, &
                           ignoreComment=ignoreComment0, &
                           commentSymbol=commentSymbol)

  IF (isok) THEN
    CALL aline%Split(tokens=tokens, sep=sep0)
    totalTokens = SIZE(tokens)
    ans(2) = MAX(ans(2), totalTokens)
    ans(1) = ans(1) + 1
  END IF

  aline = ""

END DO readLoop

CALL obj%REWIND()

IF (ALLOCATED(tokens)) DEALLOCATE (tokens)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetTotalDataBounds

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE GetMethods
