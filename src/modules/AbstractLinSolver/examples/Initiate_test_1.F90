!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate and deallocate the AbstractLinSolver_ part of a solver
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_, its
! native child. AbstractLinSolverInitiate and AbstractLinSolverDeallocate
! act only on the data of AbstractLinSolver_.
!
! After AbstractLinSolverInitiate the solver is initiated, the counters
! and errors are zero and the matrix pointer is null. After
! AbstractLinSolverDeallocate the solver is not initiated.

PROGRAM main
USE AbstractLinSolver_Class, ONLY: AbstractLinSolverDeallocate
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
CLASS(AbstractMatrixField_), POINTER :: amat

CALL e%SetQuietMode(math%yes)

! Test 1: a new solver is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new: IsInitiated is false")
END BLOCK

! Test 2: AbstractLinSolverInitiate
BLOCK
  INTEGER(I4B) :: ierr, iter
  REAL(DFP) :: normRes, error0, err

  CALL obj%SetParam(ierr=3, iter=7, normRes=1.0_DFP, error0=2.0_DFP, &
                    ERROR=3.0_DFP)
  CALL AbstractLinSolverInitiate(obj=obj)
  CALL obj%GetParam(ierr=ierr, iter=iter, normRes=normRes, &
                    error0=error0, ERROR=err)

  CALL OK(obj%IsInitiated(), "Initiate: IsInitiated")
  CALL OK(ierr .EQ. 0, "Initiate: ierr = 0")
  CALL OK(iter .EQ. 0, "Initiate: iter = 0")
  CALL OK(normRes .EQ. 0.0_DFP, "Initiate: normRes = 0")
  CALL OK(error0 .EQ. 0.0_DFP, "Initiate: error0 = 0")
  CALL OK(err .EQ. 0.0_DFP, "Initiate: error = 0")
  amat => obj%GetMatrixPointer()
  CALL OK(.NOT. ASSOCIATED(amat), "Initiate: amat is null")
END BLOCK

! Test 3: AbstractLinSolverDeallocate
BLOCK
  LOGICAL(LGT) :: isok

  CALL AbstractLinSolverDeallocate(obj=obj)
  isok = .NOT. obj%IsInitiated()
  CALL OK(isok, "Deallocate: IsInitiated is false")
  CALL OK(obj%verbosity .EQ. 0, "Deallocate: verbosity = 0")
  amat => obj%GetMatrixPointer()
  CALL OK(.NOT. ASSOCIATED(amat), "Deallocate: amat is null")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
