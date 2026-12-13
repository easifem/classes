!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing PrecondOptToInteger method of LinSolverOpt class
!
! PrecondOptToInteger converts the side of preconditioning to its
! integer code. An unknown name gives the code of no preconditioning.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE ExceptionHandler_Class, ONLY: e
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: left, right and both sides
BLOCK
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("LEFT") .EQ. &
          TypePrecondOpt%left, "LEFT")
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("right") .EQ. &
          TypePrecondOpt%right, "right")
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("LEFTRIGHT") .EQ. &
          TypePrecondOpt%both, "LEFTRIGHT")
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("RIGHTLEFT") .EQ. &
          TypePrecondOpt%both, "RIGHTLEFT")
END BLOCK

! Test 2: long names
BLOCK
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("LEFT_PRECONDITION") .EQ. &
          TypePrecondOpt%left, "LEFT_PRECONDITION")
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("RIGHT_PRECONDITION") &
          .EQ. TypePrecondOpt%right, "RIGHT_PRECONDITION")
END BLOCK

! Test 3: other names give no preconditioning
BLOCK
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("NO") .EQ. &
          TypePrecondOpt%NONE, "NO")
  CALL OK(TypeLinSolverOpt%PrecondOptToInteger("xyz") .EQ. &
          TypePrecondOpt%NONE, "unknown name")
END BLOCK

END PROGRAM main
