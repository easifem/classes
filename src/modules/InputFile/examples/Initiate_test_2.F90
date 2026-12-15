!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate stores the comment, separator and delimiter
!
! Initiate stores the optional arguments comment, separator and
! delimiter in the components of the same name.
!
! The tests check that:
!
! - without these arguments, the components keep their defaults,
! - the given values are stored.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE InputFile_Class, ONLY: InputFile_
USE InputFile_Class, ONLY: TypeInputFile
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Initiate_test_2.txt"

CALL e%SetQuietMode(math%yes)

CALL MakeInput(filename)

! Test 1: the defaults are kept
BLOCK
  TYPE(InputFile_) :: infile
  CALL infile%Initiate(filename=filename)
  CALL OK(infile%comment .EQ. TypeInputFile%comment, "default: comment")
  CALL OK(infile%separator .EQ. TypeInputFile%separator, &
          "default: separator")
  CALL OK(infile%delimiter .EQ. TypeInputFile%delimiter, &
          "default: delimiter")
  CALL infile%Clear()
END BLOCK

! Test 2: the given values are stored
BLOCK
  TYPE(InputFile_) :: infile
  CALL infile%Initiate(filename=filename, comment="!", separator=",", &
                       delimiter=";")
  CALL OK(infile%comment .EQ. "!", "given: comment")
  CALL OK(infile%separator .EQ. ",", "given: separator")
  CALL OK(infile%delimiter .EQ. ";", "given: delimiter")
  CALL infile%OPEN()
  CALL infile%Clear(Delete=math%yes)
END BLOCK

CONTAINS

! Writes the input file of the test
SUBROUTINE MakeInput(fname)
  CHARACTER(*), INTENT(IN) :: fname
  INTEGER(I4B) :: iunit

  OPEN (NEWUNIT=iunit, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  WRITE (iunit, "(A)") "first line"
  CLOSE (iunit)
END SUBROUTINE MakeInput

END PROGRAM main
