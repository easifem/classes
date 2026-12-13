!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find a keyword in comment lines, moving backward
!
! The test writes a short file with a `!>` docblock between two Fortran
! lines. It reads the docblock and then searches backward for `!>`.
!
! The tests check that:
!
! - the backward search stops at the keyword line, and the file is left
!   just before that line,
! - without a match the search stops at the first non-comment line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = &
                           "SearchKeywordInCommentAtStartBack_test_1.txt"
CHARACTER(24), PARAMETER :: sample(5) = [CHARACTER(24) :: &
  & "x = 0", &
  & "!> author: Me", &
  & "! date: today", &
  & "! summary: s", &
  & "y = 1"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL SkipLines(4)

! Test 1: search backward for the keyword
BLOCK
  CALL obj%SearchKeywordInCommentAtStartBack( &
    aline=aline, keyword="!>", lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "keyword found")
  CALL OK(aline%chars() .EQ. "!> author: Me", "keyword line returned")
  CALL OK(lineLoc .EQ. 1, "lineLoc just before the keyword line")
  CALL ReadOneLine()
  CALL OK(aline%chars() .EQ. "!> author: Me", &
          "next read gives the keyword line")
END BLOCK

! Test 2: no match, stop at the first non-comment line
BLOCK
  CALL SkipLines(2)
  CALL obj%SearchKeywordInCommentAtStartBack( &
    aline=aline, keyword="!#", lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(.NOT. isFound, "no match: isFound is false")
  CALL OK(lineLoc .EQ. 0, "no match: stops at the Fortran line")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                  SkipLines
!----------------------------------------------------------------------------

! Read n raw lines and advance lineLoc
SUBROUTINE SkipLines(n)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B) :: ii

  DO ii = 1, n
    CALL ReadOneLine()
  END DO
END SUBROUTINE SkipLines

!----------------------------------------------------------------------------
!                                                                ReadOneLine
!----------------------------------------------------------------------------

! Read one raw line into aline and advance lineLoc
SUBROUTINE ReadOneLine()
  INTEGER(I4B) :: iostat
  CHARACTER(256) :: iomsg

  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  lineLoc = lineLoc + 1
END SUBROUTINE ReadOneLine

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, ii

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO ii = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(ii))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
