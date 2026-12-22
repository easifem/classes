!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetParam of a linear solver that has not solved anything
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_. Right
! after AbstractLinSolverInitiate all values are the initial ones, and
! the solver has no matrix.

PROGRAM main
USE AbstractLinSolver_Class, ONLY: AbstractLinSolverInitiate
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolver_) :: obj

CALL e%SetQuietMode(math%yes)
CALL AbstractLinSolverInitiate(obj=obj)

! Test 1: initial values
BLOCK
  INTEGER(I4B) :: ierr, iter
  LOGICAL(LGT) :: isInit

  CALL obj%GetParam(ierr=ierr, iter=iter, isInitiated=isInit)
  CALL OK(isInit, "isInitiated")
  CALL OK(ierr .EQ. 0, "ierr = 0")
  CALL OK(iter .EQ. 0, "iter = 0")
END BLOCK

! Test 2: errors, verbosity and matrix
BLOCK
  CLASS(AbstractMatrixField_), POINTER :: amat
  REAL(DFP) :: normRes, error0, err
  INTEGER(I4B) :: verbosity

  amat => NULL()
  CALL obj%GetParam(normRes=normRes, error0=error0, ERROR=err, &
                    verbosity=verbosity, amat=amat)
  CALL OK(ALL([normRes, error0, err] .EQ. 0.0_DFP), "errors = 0")
  CALL OK(verbosity .EQ. 0, "verbosity = 0")
  CALL OK(.NOT. ASSOCIATED(amat), "amat is null")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
