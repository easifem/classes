!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetParam method of LinSolverOpt class
!
! GetParam returns only the options that are asked for.
! A new object returns the defaults of TypeLinSolverOpt.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: defaults of a new object
BLOCK
  LOGICAL(LGT) :: isInitiated, initx_zeros
  CHARACTER(128) :: engine
  INTEGER(I4B) :: solverName, maxIter, p_name
  REAL(DFP) :: rtol, p_hybrid_tol

  CALL obj%GetParam(isInitiated=isInitiated, engine=engine, &
                    solverName=solverName, maxIter=maxIter, &
                    p_name=p_name, rtol=rtol, initx_zeros=initx_zeros, &
                    p_hybrid_tol=p_hybrid_tol)

  CALL OK(.NOT. isInitiated, "GetParam default isInitiated")
  CALL OK(engine .EQ. TypeLinSolverOpt%engine, "GetParam default engine")
  CALL OK(solverName .EQ. TypeLinSolverOpt%solverName, &
          "GetParam default solverName")
  CALL OK(maxIter .EQ. TypeLinSolverOpt%maxIter, &
          "GetParam default maxIter")
  CALL OK(p_name .EQ. TypeLinSolverOpt%p_name, "GetParam default p_name")
  CALL OK(rtol .EQ. TypeLinSolverOpt%rtol, "GetParam default rtol")
  CALL OK(initx_zeros .EQV. TypeLinSolverOpt%initx_zeros, &
          "GetParam default initx_zeros")
  CALL OK(p_hybrid_tol .EQ. TypeLinSolverOpt%hybrid_tol, &
          "GetParam default p_hybrid_tol")
END BLOCK

! Test 2: values set by SetParam are returned
BLOCK
  INTEGER(I4B) :: p_is_m, p_hybrid_i, p_adds_iter
  REAL(DFP) :: p_is_alpha, p_saamg_theta, p_iluc_drop
  LOGICAL(LGT) :: p_saamg_unsym

  CALL obj%SetParam(p_is_m=4, p_is_alpha=0.5_DFP, p_hybrid_i=9, &
                    p_adds_iter=2, p_saamg_theta=0.1_DFP, &
                    p_saamg_unsym=.TRUE., p_iluc_drop=0.02_DFP)
  CALL obj%GetParam(p_is_m=p_is_m, p_is_alpha=p_is_alpha, &
                    p_hybrid_i=p_hybrid_i, p_adds_iter=p_adds_iter, &
                    p_saamg_theta=p_saamg_theta, &
                    p_saamg_unsym=p_saamg_unsym, p_iluc_drop=p_iluc_drop)

  CALL OK(p_is_m .EQ. 4, "GetParam p_is_m")
  CALL OK(ABS(p_is_alpha - 0.5_DFP) .LT. tol, "GetParam p_is_alpha")
  CALL OK(p_hybrid_i .EQ. 9, "GetParam p_hybrid_i")
  CALL OK(p_adds_iter .EQ. 2, "GetParam p_adds_iter")
  CALL OK(ABS(p_saamg_theta - 0.1_DFP) .LT. tol, "GetParam p_saamg_theta")
  CALL OK(p_saamg_unsym, "GetParam p_saamg_unsym")
  CALL OK(ABS(p_iluc_drop - 0.02_DFP) .LT. tol, "GetParam p_iluc_drop")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
