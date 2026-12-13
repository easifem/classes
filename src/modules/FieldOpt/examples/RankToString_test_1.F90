!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Convert a rank code to its name with RankToString
!
! RankToString returns SCALAR, VECTOR or MATRIX for the rank codes
! TypeFieldOpt%scalar, TypeFieldOpt%vector and TypeFieldOpt%matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: names of the three rank codes
BLOCK
  CALL OK(TypeFieldOpt%RankToString(TypeFieldOpt%scalar) .EQ. "SCALAR", &
          "RankToString: SCALAR")
  CALL OK(TypeFieldOpt%RankToString(TypeFieldOpt%vector) .EQ. "VECTOR", &
          "RankToString: VECTOR")
  CALL OK(TypeFieldOpt%RankToString(TypeFieldOpt%matrix) .EQ. "MATRIX", &
          "RankToString: MATRIX")
END BLOCK

! Test 2: the rank codes are 1, 2 and 3
BLOCK
  CALL OK(TypeFieldOpt%RankToString(1) .EQ. "SCALAR", &
          "RankToString: 1 is SCALAR")
  CALL OK(TypeFieldOpt%RankToString(3) .EQ. "MATRIX", &
          "RankToString: 3 is MATRIX")
END BLOCK

END PROGRAM main
