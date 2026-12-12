!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondILUC method of LinSolverOpt class
!
! SetPrecondILUC sets drop and rate of the Crout ILU preconditioner.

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
  CALL obj%SetPrecondILUC(p_iluc_drop=0.01_DFP, p_iluc_rate=3.0_DFP)
  CALL OK(ABS(obj%GetIlucDrop() - 0.01_DFP) .LT. tol, &
          "SetPrecondILUC drop")
  CALL OK(ABS(obj%GetIlucRate() - 3.0_DFP) .LT. tol, &
          "SetPrecondILUC rate")
END BLOCK

! Test 2: only rate given, drop unchanged
BLOCK
  CALL obj%SetPrecondILUC(p_iluc_rate=4.0_DFP)
  CALL OK(ABS(obj%GetIlucRate() - 4.0_DFP) .LT. tol, &
          "SetPrecondILUC rate only")
  CALL OK(ABS(obj%GetIlucDrop() - 0.01_DFP) .LT. tol, &
          "SetPrecondILUC keeps drop")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
