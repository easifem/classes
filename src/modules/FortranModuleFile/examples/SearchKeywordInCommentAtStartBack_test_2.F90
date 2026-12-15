!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Find a keyword on the first line, moving backward
!
! The test writes a docblock that starts on the first line of the file.
! It reads the docblock and then searches backward for `!>`.
!
! The tests check that the keyword on the first line is found, and that
! the file is left at its start.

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
                           "SearchKeywordInCommentAtStartBack_test_2.txt"
CHARACTER(24), PARAMETER :: sample(3) = [CHARACTER(24) :: &
  & "!> author: Me", &
  & "! summary: s", &
  & "y = 1"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, iline, iostat
LOGICAL(LGT) :: isFound
CHARACTER(256) :: iomsg

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
DO iline = 1, 2
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  lineLoc = lineLoc + 1
END DO

! Test 1: the keyword is on the first line
BLOCK
  CALL obj%SearchKeywordInCommentAtStartBack( &
    aline=aline, keyword="!>", lineLoc=lineLoc, &
    numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "keyword on the first line is found")
  CALL OK(lineLoc .EQ. 0, "lineLoc at the start of the file")
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL OK(aline%chars() .EQ. "!> author: Me", &
          "next read gives the keyword line")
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
