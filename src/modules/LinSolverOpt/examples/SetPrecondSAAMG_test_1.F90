!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondSAAMG method of LinSolverOpt class
!
! SetPrecondSAAMG sets theta and unsym of the SA-AMG preconditioner.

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
  CALL obj%SetPrecondSAAMG(p_saamg_theta=0.08_DFP, p_saamg_unsym=.TRUE.)
  CALL OK(ABS(obj%GetSaamgTheta() - 0.08_DFP) .LT. tol, &
          "SetPrecondSAAMG theta")
  CALL OK(obj%GetSaamgUnsym(), "SetPrecondSAAMG unsym")
END BLOCK

! Test 2: only unsym given, theta unchanged
BLOCK
  CALL obj%SetPrecondSAAMG(p_saamg_unsym=.FALSE.)
  CALL OK(.NOT. obj%GetSaamgUnsym(), "SetPrecondSAAMG unsym only")
  CALL OK(ABS(obj%GetSaamgTheta() - 0.08_DFP) .LT. tol, &
          "SetPrecondSAAMG keeps theta")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
