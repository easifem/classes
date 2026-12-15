! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(FortranModuleFile_Class) SearchMethods
USE ExceptionHandler_Class, ONLY: e
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fileopt => TypeFileOpt
USE Display_Method, ONLY: Display
USE InputUtility, ONLY: Input

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                             SearchKeywordInCommentAtStart
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchKeywordInCommentAtStart
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SearchKeywordInCommentAtStart()"
#endif

CHARACTER(*), PARAMETER :: commentString = "!"
INTEGER(I4B) :: iostat
CHARACTER(fileopt%fortranLineLen) :: fixstr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

numLineRead = 0
isFound = math%no

DO
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=fixstr)
  lineLoc = lineLoc + 1
  numLineRead = numLineRead + 1

  ! Exit if end of file is reached
  isok = obj%isEOF()
  IF (isok) EXIT

  ! Skip if the line is blank line
  isok = aline%LEN_TRIM() .EQ. 0
  IF (isok) CYCLE

  ! skip if line is not comment
  isok = aline%start_with(prefix=commentString)
  IF (.NOT. isok) THEN
    CALL obj%BACKSPACE()
    lineLoc = lineLoc - 1
    numLineRead = numLineRead - 1
    EXIT
  END IF

  ! Skip if the line does not contains the keyword
  isFound = aline%start_with(prefix=keyword)
  IF (isFound) EXIT
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchKeywordInCommentAtStart

!----------------------------------------------------------------------------
!                                          SearchKeywordInCommentAtStartBack
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchKeywordInCommentAtStartBack
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SearchKeywordInCommentAtStartBack()"
#endif

CHARACTER(*), PARAMETER :: commentString = "!"
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

numLineRead = 0
isFound = math%no

loop1: DO
  ! Exit if there is no line before the current position
  isok = lineLoc .EQ. 0
  IF (isok) EXIT loop1

  CALL ReadLineBack(obj=obj, aline=aline, lineLoc=lineLoc, &
                    numLineRead=numLineRead)

  ! Exit if the line contains the keyword, we are done here
  isFound = aline%start_with(prefix=keyword)
  IF (isFound) EXIT loop1

  ! Exit if the line is not a comment including a blanklines
  isok = aline%start_with(prefix=commentString)
  IF (.NOT. isok) EXIT loop1
END DO loop1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchKeywordInCommentAtStartBack

!----------------------------------------------------------------------------
!                                                         SkipBlankLinesBack
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SkipBlankLinesBack
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SkipBlankLinesBack()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

numLineRead = 0

loop1: DO
  ! Exit if there is no line before the current position
  isok = lineLoc .EQ. 0
  IF (isok) EXIT loop1

  CALL ReadLineBack(obj=obj, aline=aline, lineLoc=lineLoc, &
                    numLineRead=numLineRead)

  ! Exit if the line is not blank, we are done here
  isok = aline%LEN_TRIM() .EQ. 0
  IF (.NOT. isok) EXIT loop1
END DO loop1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SkipBlankLinesBack

!----------------------------------------------------------------------------
!                                                               ReadLineBack
!----------------------------------------------------------------------------

! Reads line lineLoc, the line just before the current position.
! The file is left before that line, so the next read returns it again,
! and lineLoc decreases by one. Call it only when lineLoc is not 0.
SUBROUTINE ReadLineBack(obj, aline, lineLoc, numLineRead)
  CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
  !! Fortran module file
  TYPE(String), INTENT(INOUT) :: aline
  !! the line read, without leading and trailing spaces
  INTEGER(I4B), INTENT(INOUT) :: lineLoc
  !! number of the current line, it decreases by one
  INTEGER(I4B), INTENT(INOUT) :: numLineRead
  !! number of lines read, it increases by one

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadLineBack()"
#endif
  INTEGER(I4B) :: iostat
  CHARACTER(fileopt%fortranLineLen) :: fixstr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL obj%BACKSPACE()
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=fixstr)
  CALL obj%BACKSPACE()

  ! ReadFortranLine also removes these spaces
  aline = TRIM(ADJUSTL(aline%chars()))

  lineLoc = lineLoc - 1
  numLineRead = numLineRead + 1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadLineBack

!----------------------------------------------------------------------------
!                                               SearchKeywordInSourceAtStart
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchKeywordInSourceAtStart
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "SearchKeywordInSourceAtStart()"
#endif

CHARACTER(*), PARAMETER :: commentString = "!"
INTEGER(I4B) :: numLineRead0
LOGICAL(LGT) :: isok, readSingleLine0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

numLineRead = 0
isFound = math%no
readSingleLine0 = Input(option=readSingleLine, default=math%no)

DO
  CALL obj%ReadFortranLine( &
    aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, isfound=isok, &
    readSingleLine=math%no)
  numLineRead = numLineRead + numLineRead0

  ! exit if isok is false
  IF (.NOT. isok) EXIT

  ! exit if the line contains the keyword
  isFound = aline%start_with(prefix=keyword)
  IF (isFound) EXIT

  ! exit if readSingleLine
  IF (readSingleLine0) EXIT
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchKeywordInSourceAtStart

!----------------------------------------------------------------------------
!                                                             SearchUserTypes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchUserTypes
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SearchUserTypes()"
#endif

CHARACTER(*), PARAMETER :: commentString = "!"
TYPE(String) :: keywords(3)
INTEGER(I4B) :: ikey, tkeys, numLineRead0
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

keywords(1) = "TYPE ::"
keywords(2) = "TYPE, EXTENDS"
keywords(3) = "TYPE, ABSTRACT"
tkeys = 3

isFound = math%no
caseType = math%zero_i
numLineRead = 0

loop1: DO
  CALL obj%ReadFortranLine( &
    aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, isfound=isok, &
    readSingleLine=math%no)
  numLineRead = numLineRead + numLineRead0

  ! Exit if isok is false
  IF (.NOT. isok) EXIT loop1

  loop2: DO ikey = 1, tkeys
    isFound = aline%start_with(prefix=keywords(ikey)%chars())
    IF (isFound) THEN
      caseType = ikey
      EXIT loop1
    END IF
  END DO loop2

END DO loop1

DO ikey = 1, tkeys
  keywords(ikey) = ""
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchUserTypes

!----------------------------------------------------------------------------
!                                                         SearchUserTypesBack
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchUserTypesBack
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SearchUserTypesBack()"
#endif

TYPE(String) :: keywords(3)
INTEGER(I4B) :: ikey, tkeys
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

keywords(1) = "TYPE ::"
keywords(2) = "TYPE, EXTENDS"
keywords(3) = "TYPE, ABSTRACT"
tkeys = 3

isFound = math%no
caseType = math%zero_i
numLineRead = 0

loop1: DO
  ! Exit if there is no line before the current position
  isok = lineLoc .EQ. 0
  IF (isok) EXIT loop1

  CALL ReadLineBack(obj=obj, aline=aline, lineLoc=lineLoc, &
                    numLineRead=numLineRead)

  loop2: DO ikey = 1, tkeys
    isFound = aline%start_with(prefix=keywords(ikey)%chars())
    IF (isFound) THEN
      caseType = ikey
      EXIT loop1
    END IF
  END DO loop2
END DO loop1

DO ikey = 1, tkeys
  keywords(ikey) = ""
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchUserTypesBack

!----------------------------------------------------------------------------
!                                                           SearchProcedures
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchProcedures
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SearchProcedures()"
#endif

CHARACTER(*), PARAMETER :: moduleProcedureStr = "MODULE PROCEDURE"
CHARACTER(*), PARAMETER :: procedureStr = "PROCEDURE"
INTEGER(I4B), PARAMETER :: tkeys = 2
TYPE(String) :: keywords(tkeys), nextLine
INTEGER(I4B) :: ikey, iline, numLineRead0, lineLoc0
LOGICAL(LGT) :: isok, isNameList

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

keywords(1) = "INTERFACE"
keywords(2) = "ABSTRACT INTERFACE"

isFound = math%no
caseType = math%zero_i
numLineRead = 0

loop1: DO
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead0, isfound=isok, &
                           readSingleLine=math%no)
  numLineRead = numLineRead + numLineRead0

  ! Exit if the above method returns not isok
  IF (.NOT. isok) EXIT loop1

  loop2: DO ikey = 1, tkeys
    isFound = aline%start_with(prefix=keywords(ikey)%chars())
    IF (isFound) EXIT loop2
  END DO loop2

  IF (.NOT. isFound) CYCLE loop1

  ! Read the first statement of the block. It tells a block with
  ! interface bodies from a generic block that only lists names
  lineLoc0 = lineLoc
  CALL obj%ReadFortranLine(aline=nextLine, lineLoc=lineLoc0, &
                           numLineRead=numLineRead0, isfound=isok, &
                           readSingleLine=math%no)

  isNameList = nextLine%start_with(prefix=moduleProcedureStr) .OR. &
               nextLine%start_with(prefix=procedureStr)

  ! Skip the generic block, it declares no new procedure
  IF (isNameList) THEN
    isFound = math%no
    lineLoc = lineLoc0
    numLineRead = numLineRead + numLineRead0
    CYCLE loop1
  END IF

  ! Put the first statement back
  DO iline = 1, numLineRead0
    CALL obj%BACKSPACE()
  END DO

  caseType = ikey
  EXIT loop1

END DO loop1

DO ikey = 1, tkeys
  keywords(ikey) = ""
END DO
nextLine = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchProcedures

!----------------------------------------------------------------------------
!                                                        SearchProceduresBack
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SearchProceduresBack
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SearchProceduresBack()"
#endif

INTEGER(I4B), PARAMETER :: tkeys = 2
TYPE(String) :: keywords(tkeys)
INTEGER(I4B) :: ikey
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

keywords(1) = "INTERFACE"
keywords(2) = "ABSTRACT INTERFACE"

isFound = math%no
caseType = math%zero_i
numLineRead = 0

loop1: DO
  ! Exit if there is no line before the current position
  isok = lineLoc .EQ. 0
  IF (isok) EXIT loop1

  CALL ReadLineBack(obj=obj, aline=aline, lineLoc=lineLoc, &
                    numLineRead=numLineRead)

  loop2: DO ikey = 1, tkeys
    isFound = aline%start_with(prefix=keywords(ikey)%chars())
    IF (isFound) THEN
      caseType = ikey
      EXIT loop1
    END IF
  END DO loop2
END DO loop1

DO ikey = 1, tkeys
  keywords(ikey) = ""
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SearchProceduresBack

!----------------------------------------------------------------------------
!                                                             Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SearchMethods
