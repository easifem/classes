!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read Fortran lines with ReadFortranLine
!
! The test writes a short source file with comments, a blank line and a
! line continued with `&`. It reads the file line by line.
!
! The tests check that:
!
! - comments and blank lines are skipped, and a continued line is
!   joined with a line feed,
! - with readSingleLine true, a comment line is returned with
!   isFound false,
! - a plain line is read, and lineLoc counts the lines read,
! - at the end of the file isFound is false.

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

CHARACTER(*), PARAMETER :: fname = "ReadFortranLine_test_1.txt"
CHARACTER(24), PARAMETER :: sample(7) = [CHARACTER(24) :: &
  & "! comment", &
  & "", &
  & "x = a + &", &
  & "  b", &
  & "! another comment", &
  & "y = 1", &
  & "! last comment"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: skip comment and blank line, join the continued line
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(isFound, "continued line: isFound")
  CALL OK(aline%chars() .EQ. "x = a + &"//CHAR_LF//"b", &
          "continued line: joined with a line feed")
  CALL OK(lineLoc .EQ. 4 .AND. numLineRead .EQ. 4, &
          "continued line: lineLoc and numLineRead")
END BLOCK

! Test 2: readSingleLine returns a comment line with isFound false
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%yes)
  CALL OK(.NOT. isFound, "single line comment: isFound is false")
  CALL OK(aline%chars() .EQ. "! another comment", &
          "single line comment: aline is the comment")
  CALL OK(lineLoc .EQ. 5, "single line comment: lineLoc")
END BLOCK

! Test 3: a plain line
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(isFound .AND. aline%chars() .EQ. "y = 1", "plain line")
  CALL OK(lineLoc .EQ. 6 .AND. numLineRead .EQ. 1, "plain line: lineLoc")
END BLOCK

! Test 4: only a comment is left, so isFound is false
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(.NOT. isFound, "end of file: isFound is false")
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
