!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetParam of a linear solver whose residual history is empty
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_. Right
! after AbstractLinSolverInitiate the residual history res is not
! allocated. GetParam(res=r) must then return an unallocated r, and the
! other values are the initial ones.

PROGRAM main
USE AbstractLinSolver_Class, ONLY: AbstractLinSolverInitiate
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

! Test 2: res is not allocated in the solver
BLOCK
  REAL(DFP), ALLOCATABLE :: res(:)

  CALL obj%GetParam(res=res)
  CALL OK(.NOT. ALLOCATED(res), "res is not allocated")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
