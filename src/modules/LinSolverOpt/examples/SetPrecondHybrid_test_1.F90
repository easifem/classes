!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondHybrid method of LinSolverOpt class
!
! SetPrecondHybrid sets the hybrid preconditioner options that are
! given.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set all hybrid options
BLOCK
  CALL obj%SetPrecondHybrid( &
    p_hybrid_i=TypeSolverNameOpt%gmres, p_hybrid_maxiter=15, &
    p_hybrid_tol=1.0E-4_DFP, p_hybrid_omega=1.2_DFP, p_hybrid_ell=3, &
    p_hybrid_restart=25)

  CALL OK(obj%GetHybridI() .EQ. TypeSolverNameOpt%gmres, &
          "SetPrecondHybrid hybrid_i")
  CALL OK(obj%GetHybridMaxIter() .EQ. 15, "SetPrecondHybrid maxiter")
  CALL OK(ABS(obj%GetHybridTol() - 1.0E-4_DFP) .LT. tol, &
          "SetPrecondHybrid tol")
  CALL OK(ABS(obj%GetHybridOmega() - 1.2_DFP) .LT. tol, &
          "SetPrecondHybrid omega")
  CALL OK(obj%GetHybridEll() .EQ. 3, "SetPrecondHybrid ell")
  CALL OK(obj%GetHybridRestart() .EQ. 25, "SetPrecondHybrid restart")
END BLOCK

! Test 2: absent options are unchanged
BLOCK
  CALL obj%SetPrecondHybrid(p_hybrid_ell=5)
  CALL OK(obj%GetHybridEll() .EQ. 5, "SetPrecondHybrid ell only")
  CALL OK(obj%GetHybridMaxIter() .EQ. 15, "SetPrecondHybrid keeps maxiter")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
