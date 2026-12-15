!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing GetNSDFromName with names shorter than two characters

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CoordOpt_Class, ONLY: GetNSDFromName
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: an empty name gives the default
BLOCK
  CALL OK(GetNSDFromName("") .EQ. 3, "GetNSDFromName: empty name")
END BLOCK

! Test 2: a one character name must not read the character after it
BLOCK
  CHARACTER(2) :: name

  name = "2D"
  CALL OK(GetNSDFromName(name(1:1)) .EQ. 3, "GetNSDFromName: 2")

  name = "1D"
  CALL OK(GetNSDFromName(name(1:1)) .EQ. 3, "GetNSDFromName: 1")
END BLOCK

! Test 3: longer names use the first two characters
BLOCK
  CALL OK(GetNSDFromName("1d_h") .EQ. 1, "GetNSDFromName: 1d_h")
  CALL OK(GetNSDFromName("axisym") .EQ. 2, "GetNSDFromName: axisym")
END BLOCK

END PROGRAM main
