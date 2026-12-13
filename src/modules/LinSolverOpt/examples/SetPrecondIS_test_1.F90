!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondIS method of LinSolverOpt class
!
! SetPrecondIS sets m and alpha of the I+S preconditioner.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set both options
BLOCK
  CALL obj%SetPrecondIS(p_is_m=4, p_is_alpha=0.25_DFP)
  CALL OK(obj%GetIsM() .EQ. 4, "SetPrecondIS m")
  CALL OK(ABS(obj%GetIsAlpha() - 0.25_DFP) .LT. tol, "SetPrecondIS alpha")
END BLOCK

! Test 2: only alpha given, m unchanged
BLOCK
  CALL obj%SetPrecondIS(p_is_alpha=0.75_DFP)
  CALL OK(obj%GetIsM() .EQ. 4, "SetPrecondIS keeps m")
  CALL OK(ABS(obj%GetIsAlpha() - 0.75_DFP) .LT. tol, &
          "SetPrecondIS alpha only")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
