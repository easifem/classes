!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the echo unit of an input file
!
! SetEchoUnit accepts a positive unit number that is not stdout or
! stderr. For any other value it raises an error and keeps the old
! unit. The test turns off stop-on-error to check this.
!
! The tests check that:
!
! - a valid unit is stored,
! - zero, a negative unit and stdout are refused with an error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
USE InputFile_Class, ONLY: InputFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(InputFile_) :: infile
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a valid unit
BLOCK
  CALL infile%SetEchoUnit(91)
  CALL OK(infile%GetEchoUnit() .EQ. 91, "SetEchoUnit: valid unit")
END BLOCK

! Test 2: zero is refused
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%SetEchoUnit(0)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "SetEchoUnit: zero raises an error")
  CALL OK(infile%GetEchoUnit() .EQ. 91, "SetEchoUnit: zero not stored")
END BLOCK

! Test 3: a negative unit is refused
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%SetEchoUnit(-10)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "SetEchoUnit: negative raises an error")
  CALL OK(infile%GetEchoUnit() .EQ. 91, &
          "SetEchoUnit: negative not stored")
END BLOCK

! Test 4: stdout is refused
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL infile%SetEchoUnit(stdout)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "SetEchoUnit: stdout raises an error")
  CALL OK(infile%GetEchoUnit() .EQ. 91, "SetEchoUnit: stdout not stored")
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main
