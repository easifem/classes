!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the parameters of a linear solver and get them back
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_. SetParam
! stores the run data (ierr, iter, tol, errors, res, amat) in the solver
! and passes the options (engine, maxIter, atol, rtol, ...) to its
! LinSolverOpt_. GetParam returns the same values.

PROGRAM main
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
USE MatrixField_Class, ONLY: MatrixField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(LinSolver_) :: obj
TYPE(MatrixField_), TARGET :: mat

CALL e%SetQuietMode(math%yes)

! Test 1: run data
BLOCK
  INTEGER(I4B) :: ierr, iter
  REAL(DFP) :: tol0, normRes, error0, err
  REAL(DFP), ALLOCATABLE :: res(:)

  CALL obj%SetParam(ierr=1, iter=12, tol=1.0E-6_DFP, normRes=0.5_DFP, &
                    error0=2.0_DFP, ERROR=0.25_DFP, &
                    res=[1.0_DFP, 0.5_DFP, 0.25_DFP])
  CALL obj%GetParam(ierr=ierr, iter=iter, tol=tol0, normRes=normRes, &
                    error0=error0, ERROR=err, res=res)

  CALL OK(ierr .EQ. 1, "ierr")
  CALL OK(iter .EQ. 12, "iter")
  CALL OK(ABS(tol0 - 1.0E-6_DFP) .LT. tol, "tol")
  CALL OK(ABS(normRes - 0.5_DFP) .LT. tol, "normRes")
  CALL OK(ABS(error0 - 2.0_DFP) .LT. tol, "error0")
  CALL OK(ABS(err - 0.25_DFP) .LT. tol, "error")
  CALL OK(SIZE(res) .EQ. 3, "res: size")
  CALL OK(ALL(ABS(res - [1.0_DFP, 0.5_DFP, 0.25_DFP]) .LT. tol), &
          "res: values")
END BLOCK

! Test 2: options stored in LinSolverOpt_
BLOCK
  INTEGER(I4B) :: maxIter, kss
  REAL(DFP) :: atol, rtol
  CHARACTER(32) :: engine
  LOGICAL(LGT) :: initx

  CALL obj%SetParam(engine="NATIVE_SERIAL", maxIter=250, atol=1.0E-9_DFP, &
                    rtol=1.0E-7_DFP, krylovSubspaceSize=30, &
                    initx_zeros=math%yes)
  CALL obj%GetParam(engine=engine, maxIter=maxIter, atol=atol, rtol=rtol, &
                    krylovSubspaceSize=kss, initx_zeros=initx)

  CALL OK(TRIM(engine) .EQ. "NATIVE_SERIAL", "engine")
  CALL OK(maxIter .EQ. 250, "maxIter")
  CALL OK(ABS(atol - 1.0E-9_DFP) .LT. tol, "atol")
  CALL OK(ABS(rtol - 1.0E-7_DFP) .LT. tol, "rtol")
  CALL OK(kss .EQ. 30, "krylovSubspaceSize")
  CALL OK(initx, "initx_zeros")
END BLOCK

! Test 3: amat and isInitiated
BLOCK
  CLASS(AbstractMatrixField_), POINTER :: amat
  LOGICAL(LGT) :: isInit

  CALL obj%SetParam(amat=mat, isInitiated=math%yes)
  amat => obj%GetMatrixPointer()
  CALL OK(ASSOCIATED(amat, mat), "GetMatrixPointer: amat => mat")

  amat => NULL()
  CALL obj%GetParam(amat=amat, isInitiated=isInit)
  CALL OK(ASSOCIATED(amat, mat), "GetParam: amat => mat")
  CALL OK(isInit, "GetParam: isInitiated")
  CALL OK(obj%IsInitiated(), "IsInitiated")
  amat => NULL()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
