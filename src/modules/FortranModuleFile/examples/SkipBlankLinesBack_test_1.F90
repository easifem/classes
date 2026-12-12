!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Skip blank lines, moving backward
!
! The test writes a short file with two blank lines between a comment
! and a Fortran line. It reads up to the blank lines and then skips
! them backward.
!
! The tests check that:
!
! - the blank lines are skipped and the file is left just before the
!   last non-blank line,
! - at a non-blank line the routine moves back only that line.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SkipBlankLinesBack_test_1.txt"
CHARACTER(24), PARAMETER :: sample(5) = [CHARACTER(24) :: &
  & "x = 1", &
  & "! comment", &
  & "", &
  & "", &
  & "y = 2"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, iostat
CHARACTER(256) :: iomsg

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()

! Test 1: skip the two blank lines
BLOCK
  INTEGER(I4B) :: ii
  lineLoc = 0
  DO ii = 1, 4
    CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
    lineLoc = lineLoc + 1
  END DO
  CALL obj%SkipBlankLinesBack(aline=aline, lineLoc=lineLoc, &
                              numLineRead=numLineRead)
  CALL OK(lineLoc .EQ. 1, "lineLoc before the comment line")
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL OK(aline%chars() .EQ. "! comment", "next read gives the comment")
END BLOCK

! Test 2: a non-blank line at the current position
BLOCK
  lineLoc = 1
  CALL obj%REWIND()
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL obj%SkipBlankLinesBack(aline=aline, lineLoc=lineLoc, &
                              numLineRead=numLineRead)
  CALL OK(lineLoc .EQ. 0, "non-blank line: lineLoc moves back by one")
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL OK(aline%chars() .EQ. "x = 1", "non-blank line: read it again")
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
