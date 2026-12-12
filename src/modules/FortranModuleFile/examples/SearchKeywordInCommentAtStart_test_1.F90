!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find a keyword at the start of a comment line
!
! The test writes a short file: comments, a blank line, a `!>` line and
! a Fortran line. It searches the leading comments for `!>`.
!
! The tests check that:
!
! - the search skips blank lines and other comments and stops at the
!   keyword line,
! - the search stops at the first non-comment line, gives isFound
!   false, and leaves that line to be read next.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchKeywordInCommentAtStart_test_1.txt"
CHARACTER(*), PARAMETER :: keyword = "!>"
CHARACTER(24), PARAMETER :: sample(6) = [CHARACTER(24) :: &
  & "! line one", &
  & "", &
  & "! line two", &
  & "!> author: Me", &
  & "! date: today", &
  & "x = 1"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: find the keyword line
BLOCK
  CALL obj%SearchKeywordInCommentAtStart( &
    aline=aline, keyword=keyword, lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "keyword found")
  CALL OK(aline%chars() .EQ. "!> author: Me", "keyword line returned")
  CALL OK(lineLoc .EQ. 4 .AND. numLineRead .EQ. 4, &
          "lineLoc and numLineRead at the keyword line")
END BLOCK

! Test 2: stop at the first non-comment line
BLOCK
  CALL obj%SearchKeywordInCommentAtStart( &
    aline=aline, keyword=keyword, lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(.NOT. isFound, "no keyword before the Fortran line")
  CALL OK(lineLoc .EQ. 5, "lineLoc before the Fortran line")

  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "x = 1", "Fortran line is read next")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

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
