!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the getters of the hybrid preconditioner options
!
! Tests GetHybridI, GetHybridMaxIter, GetHybridTol, GetHybridOmega,
! GetHybridEll and GetHybridRestart of LinSolverOpt.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: defaults of a new object
BLOCK
  CALL OK(obj%GetHybridI() .EQ. TypeSolverNameOpt%sor, &
          "GetHybridI default")
  CALL OK(obj%GetHybridMaxIter() .EQ. TypeLinSolverOpt%hybrid_maxiter, &
          "GetHybridMaxIter default")
  CALL OK(obj%GetHybridTol() .EQ. TypeLinSolverOpt%hybrid_tol, &
          "GetHybridTol default")
  CALL OK(obj%GetHybridOmega() .EQ. TypeLinSolverOpt%hybrid_omega, &
          "GetHybridOmega default")
  CALL OK(obj%GetHybridEll() .EQ. TypeLinSolverOpt%hybrid_ell, &
          "GetHybridEll default")
  CALL OK(obj%GetHybridRestart() .EQ. TypeLinSolverOpt%hybrid_restart, &
          "GetHybridRestart default")
END BLOCK

! Test 2: values set by Initiate
BLOCK
  CALL obj%Initiate( &
    engine="NATIVE_SERIAL", p_hybrid_i=TypeSolverNameOpt%gmres, &
    p_hybrid_maxiter=11, p_hybrid_tol=1.0E-5_DFP, &
    p_hybrid_omega=1.1_DFP, p_hybrid_ell=4, p_hybrid_restart=33)

  CALL OK(obj%GetHybridI() .EQ. TypeSolverNameOpt%gmres, "GetHybridI")
  CALL OK(obj%GetHybridMaxIter() .EQ. 11, "GetHybridMaxIter")
  CALL OK(ABS(obj%GetHybridTol() - 1.0E-5_DFP) .LT. tol, "GetHybridTol")
  CALL OK(ABS(obj%GetHybridOmega() - 1.1_DFP) .LT. tol, "GetHybridOmega")
  CALL OK(obj%GetHybridEll() .EQ. 4, "GetHybridEll")
  CALL OK(obj%GetHybridRestart() .EQ. 33, "GetHybridRestart")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
