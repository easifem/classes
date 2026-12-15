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
!
SUBMODULE(MarkdownFile_Class) WriteMethods
USE GlobalData, ONLY: CHAR_CR
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: CHAR_SPACE
USE GlobalData, ONLY: CHAR_TAB

IMPLICIT NONE

CHARACTER(*), PARAMETER :: whitespace = &
                           CHAR_SPACE//CHAR_TAB//CHAR_CR//CHAR_LF

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "MarkdownFile_Class@WriteMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           WriteFrontmatter
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteFrontmatter
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteFrontmatter()"
#endif

INTEGER(I4B) :: iostat, textStart, textEnd, lineStart, lineEnd
CHARACTER(fileopt%maxStrLen) :: iomsg
CHARACTER(:), ALLOCATABLE :: text
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

text = val%Chars()
textEnd = VERIFY(text, whitespace, BACK=.TRUE.)
isok = textEnd .EQ. 0

IF (isok) THEN

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

! Skip the opening separator, when the first nonblank line is one.
! Otherwise keep the leading blanks: they are the indentation of the text.
textStart = 1
lineStart = VERIFY(text, whitespace)
lineEnd = lineStart + INDEX(text(lineStart:textEnd), CHAR_LF) - 2
IF (lineEnd .LT. lineStart) lineEnd = textEnd
isok = IsSeparator(text(lineStart:lineEnd), obj%frontmatterSep)
IF (isok) textStart = lineEnd + 2

! Skip the closing separator, when the last nonblank line is one
lineStart = textStart &
            + INDEX(text(textStart:textEnd), CHAR_LF, BACK=.TRUE.)
isok = IsSeparator(text(lineStart:textEnd), obj%frontmatterSep)
IF (isok) textEnd = lineStart - 2

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL obj%WRITE(val=obj%frontmatterSep, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
isok = iostat .EQ. 0
CALL AssertError1(isok, myName, &
                  "cannot write the opening separator: "//TRIM(iomsg))
#endif

isok = textStart .LE. textEnd
IF (isok) THEN
  CALL obj%WRITE(val=text(textStart:textEnd), iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
  isok = iostat .EQ. 0
  CALL AssertError1(isok, myName, &
                    "cannot write the frontmatter: "//TRIM(iomsg))
#endif
END IF

CALL obj%WRITE(val=obj%frontmatterSep, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
isok = iostat .EQ. 0
CALL AssertError1(isok, myName, &
                  "cannot write the closing separator: "//TRIM(iomsg))
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteFrontmatter

!----------------------------------------------------------------------------
!                                                                IsSeparator
!----------------------------------------------------------------------------

! Returns true if line holds only sep, with or without blanks around it
PURE FUNCTION IsSeparator(line, sep) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: line
  !! one line of text
  CHARACTER(*), INTENT(IN) :: sep
  !! separator
  LOGICAL(LGT) :: ans
  !! true if the line is a separator

  INTEGER(I4B) :: first, last

  first = VERIFY(line, whitespace)
  ans = first .GT. 0
  IF (.NOT. ans) RETURN

  last = VERIFY(line, whitespace, BACK=.TRUE.)
  ans = line(first:last) .EQ. sep
END FUNCTION IsSeparator

!----------------------------------------------------------------------------
!                                                                GetFileSize
!----------------------------------------------------------------------------

! Returns the size of the open file, with all the lines written so far.
! The result is -1 when the size is not known.
FUNCTION GetFileSize(obj) RESULT(ans)
  CLASS(MarkdownFile_), INTENT(IN) :: obj
  !! markdown file
  INTEGER(INT64) :: ans
  !! size in file storage units

  INTEGER(I4B) :: unitNo, iostat
  CHARACTER(fileopt%maxStrLen) :: iomsg

  ans = -1
  unitNo = obj%GetUnitNo()
  FLUSH (UNIT=unitNo, IOSTAT=iostat, IOMSG=iomsg)
  IF (iostat .NE. 0) RETURN
  INQUIRE (UNIT=unitNo, SIZE=ans)
END FUNCTION GetFileSize

!----------------------------------------------------------------------------
!                                                           WriteBlankBefore
!----------------------------------------------------------------------------

! Writes the empty line before an element. It writes nothing when the file
! still ends with the empty line of the previous element.
SUBROUTINE WriteBlankBefore(obj)
  CLASS(MarkdownFile_), INTENT(INOUT) :: obj
  !! markdown file

  INTEGER(INT64) :: fileSize
  LOGICAL(LGT) :: isok

  fileSize = GetFileSize(obj)
  isok = fileSize .GT. 0 .AND. fileSize .EQ. obj%blankSize
  IF (isok) RETURN

  CALL obj%WriteBlank()
END SUBROUTINE WriteBlankBefore

!----------------------------------------------------------------------------
!                                                            WriteBlankAfter
!----------------------------------------------------------------------------

! Writes the empty line after an element and records where it ends
SUBROUTINE WriteBlankAfter(obj)
  CLASS(MarkdownFile_), INTENT(INOUT) :: obj
  !! markdown file

  CALL obj%WriteBlank()
  obj%blankSize = GetFileSize(obj)
END SUBROUTINE WriteBlankAfter

!----------------------------------------------------------------------------
!                                                                     WriteH1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteH1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteH1()"
#endif

TYPE(String) :: aline
CHARACTER(fileopt%maxStrLen) :: iomsg
INTEGER(I4B) :: iostat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

aline = fileopt%hash//fileopt%space//val

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL WriteBlankBefore(obj)
CALL obj%WRITE(val=aline, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
CALL AssertError1(iostat .EQ. 0, myName, &
                  "cannot write the heading: "//TRIM(iomsg))
#endif

CALL WriteBlankAfter(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteH1

!----------------------------------------------------------------------------
!                                                                     WriteH2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteH2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteH2()"
#endif

TYPE(String) :: aline
CHARACTER(fileopt%maxStrLen) :: iomsg
INTEGER(I4B) :: iostat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

aline = fileopt%hash//fileopt%hash//fileopt%space//val

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL WriteBlankBefore(obj)
CALL obj%WRITE(val=aline, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
CALL AssertError1(iostat .EQ. 0, myName, &
                  "cannot write the heading: "//TRIM(iomsg))
#endif

CALL WriteBlankAfter(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteH2

!----------------------------------------------------------------------------
!                                                             StartCodeFence
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StartCodeFence
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_StartCodeFence()"
#endif

CHARACTER(fileopt%maxStrLen) :: iomsg
INTEGER(I4B) :: iostat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL WriteBlankBefore(obj)
CALL obj%WRITE(val="```"//lang, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
CALL AssertError1(iostat .EQ. 0, myName, &
                  "cannot write the opening fence: "//TRIM(iomsg))
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_StartCodeFence

!----------------------------------------------------------------------------
!                                                             EndCodeFence
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_EndCodeFence
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_EndCodeFence()"
#endif

CHARACTER(fileopt%maxStrLen) :: iomsg
INTEGER(I4B) :: iostat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL obj%WRITE(val="```", iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
CALL AssertError1(iostat .EQ. 0, myName, &
                  "cannot write the closing fence: "//TRIM(iomsg))
#endif

CALL WriteBlankAfter(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_EndCodeFence

!----------------------------------------------------------------------------
!                                                                  WriteList
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteList
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteList()"
#endif

TYPE(String) :: aline
INTEGER(I4B) :: linelen, iostat
LOGICAL(LGT) :: isok
CHARACTER(fileopt%maxStrLen) :: iomsg

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

linelen = val%LEN_TRIM()
isok = linelen .NE. 0

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

aline = "-"//fileopt%space//val

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL obj%WRITE(val=aline, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
isok = iostat .EQ. 0
CALL AssertError1(isok, myName, &
                  "cannot write the list item: "//TRIM(iomsg))
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteList

!----------------------------------------------------------------------------
!                                                               WriteSublist
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteSublist
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteSublist()"
#endif

TYPE(String) :: aline
INTEGER(I4B) :: linelen, iostat
LOGICAL(LGT) :: isok
CHARACTER(fileopt%maxStrLen) :: iomsg

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

linelen = val%LEN_TRIM()
isok = linelen .NE. 0

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

aline = "  -"//fileopt%space//val

#ifdef DEBUG_VER
! WRITE does not set them when the file is closed, it raises an error
iostat = 0
iomsg = ""
#endif

CALL obj%WRITE(val=aline, iostat=iostat, iomsg=iomsg)

#ifdef DEBUG_VER
isok = iostat .EQ. 0
CALL AssertError1(isok, myName, &
                  "cannot write the list item: "//TRIM(iomsg))
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteSublist

!----------------------------------------------------------------------------
!                                                            Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE WriteMethods
