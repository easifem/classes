!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read `!!` doc comments with ReadDocCommentLine
!
! The test writes a short source file with doc comments that start with
! `!!`, Fortran lines and blank lines. It reads the doc comments.
!
! The tests check that:
!
! - consecutive doc lines are joined with a line feed, and the next
!   Fortran line can still be read,
! - lineLoc counts only the lines consumed (the non-doc line is put
!   back),
! - a blank line ends the doc comment, and gives isFound false when no
!   doc line was read.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadDocCommentLine_test_1.txt"
CHARACTER(*), PARAMETER :: docString = "!!"
CHARACTER(24), PARAMETER :: sample(7) = [CHARACTER(24) :: &
  & "!! first line", &
  & "  !! second line", &
  & "INTEGER :: x", &
  & "", &
  & "!! lone doc", &
  & "", &
  & "REAL :: y"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: two doc lines followed by a Fortran line
BLOCK
  CALL obj%ReadDocCommentLine(aline=aline, lineLoc=lineLoc, &
                              numLineRead=numLineRead, isFound=isFound, &
                              docString=docString)
  CALL OK(isFound, "two doc lines: isFound")
  CALL OK(aline%chars() .EQ. "!! first line"//CHAR_LF//"!! second line", &
          "two doc lines: joined with a line feed")
  CALL OK(lineLoc .EQ. 2, "two doc lines: lineLoc counts the doc lines")

  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "INTEGER :: x", &
          "two doc lines: next Fortran line is not lost")
  CALL OK(lineLoc .EQ. 3, "two doc lines: lineLoc after the next line")
END BLOCK

! Test 2: a blank line, no doc comment
BLOCK
  CALL obj%ReadDocCommentLine(aline=aline, lineLoc=lineLoc, &
                              numLineRead=numLineRead, isFound=isFound, &
                              docString=docString)
  CALL OK(.NOT. isFound, "blank line: isFound is false")
  CALL OK(aline%LEN_TRIM() .EQ. 0, "blank line: aline is empty")
END BLOCK

! Test 3: one doc line ended by a blank line
BLOCK
  CALL obj%ReadDocCommentLine(aline=aline, lineLoc=lineLoc, &
                              numLineRead=numLineRead, isFound=isFound, &
                              docString=docString)
  CALL OK(isFound .AND. aline%chars() .EQ. "!! lone doc", &
          "one doc line")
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
