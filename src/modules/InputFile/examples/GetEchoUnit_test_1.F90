!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the echo unit of an input file
!
! The tests check that GetEchoUnit returns:
!
! - -1 for a new object,
! - the unit given to SetEchoUnit.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE InputFile_Class, ONLY: InputFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(InputFile_) :: infile

CALL e%SetQuietMode(math%yes)

! Test 1: default value
BLOCK
  CALL OK(infile%GetEchoUnit() .EQ. -1, "GetEchoUnit: default -1")
END BLOCK

! Test 2: value set by SetEchoUnit
BLOCK
  CALL infile%SetEchoUnit(91)
  CALL OK(infile%GetEchoUnit() .EQ. 91, "GetEchoUnit: 91")
END BLOCK

END PROGRAM main
