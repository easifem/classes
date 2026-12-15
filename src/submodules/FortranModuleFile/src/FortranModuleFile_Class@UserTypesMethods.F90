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

SUBMODULE(FortranModuleFile_Class) UserTypesMethods
USE ExceptionHandler_Class, ONLY: e
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fileopt => TypeFileOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: CHAR_SPACE
USE InputUtility, ONLY: Input
USE MarkdownFile_Class, ONLY: MarkdownFile_

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                            ReadUserTypes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadUserTypes
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadUserTypes()"
#endif

TYPE(UserTypeData_), POINTER :: atype => NULL()
TYPE(UserTypeEntry_), POINTER :: afield => NULL()
INTEGER(I4B) :: tsize, itype, caseType, numLineRead0, tfields, ifield
TYPE(String) :: aline
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

numLineRead = 0

tsize = obj%GetTotalUserTypes(lineLoc=lineLoc)
ALLOCATE (obj%userTypes(tsize))

DO itype = 1, tsize
  CALL obj%SearchUserTypes( &
    aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, isFound=isok, &
    caseType=caseType)
  numLineRead = numLineRead + numLineRead0

  IF (.NOT. isok) EXIT

  ALLOCATE (atype)

  CALL atype%ParseLine1(aline)
  CALL UserTypeDataSetMd(obj=obj, val=atype, lineLoc=lineLoc)

  !! make fields
  tfields = obj%GetTotalFieldsInUserType()
  CALL atype%AllocateFields(tfields)
  DO ifield = 1, tfields
    ALLOCATE (afield)
    CALL obj%ReadFieldInUserType( &
      val=afield, lineLoc=lineLoc, numLineRead=numLineRead0, isFound=isok)
    numLineRead = numLineRead + numLineRead0

    CALL atype%SetFieldPointer(indx=ifield, val=afield)
  END DO

  !! make methods
  tfields = obj%GetTotalMethodsInUserType()
  CALL atype%AllocateMethods(tfields)
  DO ifield = 1, tfields
    ALLOCATE (afield)
    CALL obj%ReadFieldInUserType( &
      val=afield, lineLoc=lineLoc, numLineRead=numLineRead0, isFound=isok)
    numLineRead = numLineRead + numLineRead0

    CALL atype%SetMethodPointer(indx=ifield, val=afield)
  END DO

  ! Read END TYPE
  CALL ReadUserTypeStatement( &
    obj=obj, aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, &
    isFound=isok)
  numLineRead = numLineRead + numLineRead0
  ! check error
  IF (.NOT. isok) EXIT
  ! send the line to procedure for parsing
  CALL atype%ParseLine2(aline)

  obj%userTypes(itype)%ptr => atype

END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadUserTypes

!----------------------------------------------------------------------------
!                                                    GetTotalFieldsInUserType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalFieldsInUserType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalFieldsInUserType()"
#endif

INTEGER(I4B), PARAMETER :: texitkeys = 2
TYPE(String) :: aline, exitkeywords(texitkeys)
INTEGER(I4B) :: numLineRead, ikey, lineLoc, numLineRead0, &
                iline
LOGICAL(LGT) :: isFound, isskip, exitkeyfound

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

exitkeywords(1) = "CONTAINS"
exitkeywords(2) = "END TYPE"

! lineLoc is local, it only counts the lines read here
lineLoc = 0
numLineRead = 0

ans = 0

loop1: DO

  CALL obj%ReadFortranLine( &
    aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, &
    isFound=isFound, readSingleLine=math%no)

  numLineRead = numLineRead + numLineRead0

  ! exit if not found, if isFound is false, with above option,
  ! it means that there is fortran source code found
  IF (.NOT. isFound) EXIT loop1

  ! Check exit keywords
  loop2: DO ikey = 1, texitkeys
    exitkeyfound = aline%start_with(prefix=exitkeywords(ikey)%chars())
    IF (exitkeyfound) EXIT loop1
  END DO loop2

  ! Every other statement is a component, ReadFieldInUserType uses the
  ! same test
  isskip = IsNotUserTypeEntry(aline)
  IF (.NOT. isskip) ans = ans + 1

END DO loop1

! here we are going to back where we came from in the fortran file
DO iline = 1, numLineRead
  CALL obj%BACKSPACE()
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalFieldsInUserType

!----------------------------------------------------------------------------
!                                                 GetTotalMethodsInUserType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalMethodsInUserType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalMethodsInUserType()"
#endif

CHARACTER(*), PARAMETER :: commentString = "!"
INTEGER(I4B), PARAMETER :: tkeys = 3, texitkeys = 1
TYPE(String) :: aline, keywords(tkeys), exitkeywords(texitkeys)
INTEGER(I4B) :: numLineRead, ikey, lineLoc, numLineRead0, &
                iline
LOGICAL(LGT) :: isFound, keyfound, exitkeyfound

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! These are all the statements that declare a binding
keywords(1) = "PROCEDURE"
keywords(2) = "GENERIC"
keywords(3) = "FINAL"

exitkeywords(1) = "END TYPE"

numLineRead = 0

ans = 0

loop1: DO

  CALL obj%ReadFortranLine( &
    aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, &
    isFound=isFound, readSingleLine=math%no)

  numLineRead = numLineRead + numLineRead0

  ! exit if not found, if isFound is false, with above option,
  ! it means that there is fortran source code found
  IF (.NOT. isFound) EXIT loop1

  ! Check the keywords
  loop2: DO ikey = 1, tkeys
    keyfound = aline%start_with(prefix=keywords(ikey)%Chars())
    IF (keyfound) THEN
      ans = ans + 1
      EXIT loop2
    END IF

  END DO loop2

  IF (keyfound) CYCLE loop1

  ! Check exit keywords
  loop3: DO ikey = 1, texitkeys
    exitkeyfound = aline%start_with(prefix=exitkeywords(ikey)%Chars())
    IF (exitkeyfound) EXIT loop1
  END DO loop3

END DO loop1

! here we are going to back where we came from in the fortran file
DO iline = 1, numLineRead
  CALL obj%BACKSPACE()
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalMethodsInUserType

!----------------------------------------------------------------------------
!                                                          GetTotalUserTypes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalUserTypes
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalUserTypes()"
#endif

CHARACTER(*), PARAMETER :: commentString = "!"
TYPE(String) :: aline, keywords(3)
INTEGER(I4B) :: iostat, ikey, tkeys, iline
CHARACTER(1024) :: fixstr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

keywords(1) = "TYPE ::"
keywords(2) = "TYPE, EXTENDS"
keywords(3) = "TYPE, ABSTRACT"
tkeys = 3

CALL obj%REWIND()

ans = 0

DO
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=fixstr)
  !! check the error here

  ! Exit if end of file is reached
  isok = obj%isEOF()
  IF (isok) EXIT

  ! Skip if the line is blank line
  isok = aline%LEN_TRIM() .EQ. 0
  IF (isok) CYCLE

  ! Skip if line is comment
  isok = aline%start_with(prefix=commentString)
  IF (isok) CYCLE

  DO ikey = 1, tkeys
    isok = aline%start_with(prefix=keywords(ikey)%chars())
    IF (isok) ans = ans + 1
  END DO

END DO

CALL obj%REWIND()
DO iline = 1, lineLoc
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=fixstr)
  !! check the error here
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalUserTypes

!----------------------------------------------------------------------------
!                                                        ReadFieldInUserType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadFieldInUserType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadFieldInUserType()"
#endif

CHARACTER(*), PARAMETER :: docString = "!!"
TYPE(String) :: aline
INTEGER(I4B) :: numLineRead0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ReadUserTypeStatement( &
  obj=obj, aline=aline, lineLoc=lineLoc, numLineRead=numLineRead, &
  isFound=isFound)

! exit if not found, if isFound is false, with above option,
! it means that there is fortran source code found
IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL val%SetName(aline)

! Now we will read the docstring for the field
CALL obj%ReadDocCommentLine( &
  aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, &
  isFound=isFound, docString=docString)

numLineRead = numLineRead + numLineRead0

CALL val%SetDoc(aline)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ReadFieldInUserType

!----------------------------------------------------------------------------
!                                                         IsNotUserTypeEntry
!----------------------------------------------------------------------------

! Returns .TRUE. if a line inside a user type declares neither a
! component nor a binding. The counting and the reading methods share
! this test, so they agree on what an entry is.
FUNCTION IsNotUserTypeEntry(aline) RESULT(ans)
  TYPE(String), INTENT(IN) :: aline
  !! Fortran statement inside a user type, without leading spaces
  LOGICAL(LGT) :: ans
  !! .TRUE. if the line is not an entry

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "IsNotUserTypeEntry()"
#endif
  ! The last keyword is the start of a preprocessor line
  CHARACTER(*), PARAMETER :: skipKeywords(5) = [CHARACTER(8) :: &
    "PUBLIC", "PRIVATE", "CONTAINS", "SEQUENCE", "#"]
  INTEGER(I4B) :: ikey

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans = math%no
  keyLoop: DO ikey = 1, SIZE(skipKeywords)
    ans = aline%start_with(prefix=TRIM(skipKeywords(ikey)))
    IF (ans) EXIT keyLoop
  END DO keyLoop

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION IsNotUserTypeEntry

!----------------------------------------------------------------------------
!                                                      ReadUserTypeStatement
!----------------------------------------------------------------------------

! Reads the next component, binding or END TYPE statement of a user type.
! It skips the lines that are not an entry.
SUBROUTINE ReadUserTypeStatement(obj, aline, lineLoc, numLineRead, isFound)
  CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
  !! Fortran module file
  TYPE(String), INTENT(OUT) :: aline
  !! the statement read
  INTEGER(I4B), INTENT(INOUT) :: lineLoc
  !! number of the current line; it grows as lines are read
  INTEGER(I4B), INTENT(OUT) :: numLineRead
  !! number of lines read
  LOGICAL(LGT), INTENT(OUT) :: isFound
  !! .TRUE. when a statement is read

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadUserTypeStatement()"
#endif
  INTEGER(I4B) :: numLineRead0
  LOGICAL(LGT) :: isskip

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  numLineRead = 0

  readLoop: DO
    CALL obj%ReadFortranLine( &
      aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, &
      isFound=isFound, readSingleLine=math%no)
    numLineRead = numLineRead + numLineRead0

    IF (.NOT. isFound) EXIT readLoop

    isskip = IsNotUserTypeEntry(aline)
    IF (.NOT. isskip) EXIT readLoop
  END DO readLoop

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadUserTypeStatement

!----------------------------------------------------------------------------
!                                                         ReadUserTypePredoc
!----------------------------------------------------------------------------

SUBROUTINE UserTypeDataSetMd(obj, val, lineLoc)
  CLASS(FortranModuleFile_), INTENT(INOUT) :: obj
  !! Fortran module file
  TYPE(UserTypeData_), INTENT(INOUT) :: val
  !! data will be read in val%md
  INTEGER(I4B), INTENT(IN) :: lineLoc
  !! line location in file before calling this file
  !! after calling this routine line number will be set to the original

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "UserTypeDataSetMd()"
#endif
  TYPE(String) :: aline
  CHARACTER(*), PARAMETER :: predocmark_alt = "!>"
  CHARACTER(1024) :: fixstr
  INTEGER(I4B) :: numLineRead0, lineLoc0, caseType, iline, tline, iostat
  LOGICAL(LGT) :: isFound, isok
  TYPE(MarkdownData_) :: md

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  lineLoc0 = lineLoc

  CALL obj%SearchUserTypesBack( &
    aline=aline, lineLoc=lineLoc0, numLineRead=numLineRead0, &
    isFound=isFound, caseType=caseType)

  CALL obj%SkipBlankLinesBack( &
    aline=aline, lineLoc=lineLoc0, numLineRead=numLineRead0)

  CALL obj%SearchKeywordInCommentAtStartBack( &
    aline=aline, keyword=predocmark_alt, lineLoc=lineLoc0, &
    numLineRead=numLineRead0, isFound=isFound)

  IF (isFound) THEN
    CALL obj%ReadMarkdownData( &
      md=md, lineLoc=lineLoc0, numLineRead=numLineRead0)
    CALL val%SetMd(md)
  END IF

  ! now we need to go back where we came from
  isok = lineLoc0 .LT. lineLoc
  IF (isok) THEN
    tline = lineLoc - lineLoc0
    DO iline = 1, tline
      lineLoc0 = lineLoc0 + 1
      CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=fixstr)
    END DO
  ELSE
    tline = lineLoc0 - lineLoc
    DO iline = 1, tline
      lineLoc0 = lineLoc0 - 1
      CALL obj%BACKSPACE()
    END DO
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE UserTypeDataSetMd

!----------------------------------------------------------------------------
!                                                             Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE UserTypesMethods
