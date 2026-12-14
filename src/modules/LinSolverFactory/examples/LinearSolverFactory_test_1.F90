!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Create a linear solver from the name of its engine
!
! LinearSolverFactory allocates a pointer to a child of
! AbstractLinSolver_:
!
!- engine "NATIVE_SERIAL" gives a LinSolver_,
!- engine "LIS_OMP" gives a LinSolverLis_.
!
! The new solver is not initiated; the caller initiates it (for example
! with ImportFromToml) and deallocates the pointer.

PROGRAM main
USE AbstractLinSolver_Class, ONLY: AbstractLinSolver_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
USE LinSolverFactory, ONLY: LinearSolverFactory
USE LinSolverLis_Class, ONLY: LinSolverLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractLinSolver_), POINTER :: solver

CALL e%SetQuietMode(math%yes)

! Test 1: NATIVE_SERIAL gives a LinSolver_
solver => LinearSolverFactory("NATIVE_SERIAL")
CALL OK(ASSOCIATED(solver), "NATIVE_SERIAL: associated")
CALL OK(IsNative(solver), "NATIVE_SERIAL: LinSolver_")
CALL OK(.NOT. solver%IsInitiated(), "NATIVE_SERIAL: not initiated")
DEALLOCATE (solver)

! Test 2: LIS_OMP gives a LinSolverLis_
solver => LinearSolverFactory("LIS_OMP")
CALL OK(ASSOCIATED(solver), "LIS_OMP: associated")
CALL OK(IsLis(solver), "LIS_OMP: LinSolverLis_")
DEALLOCATE (solver)

CONTAINS

! True if obj is a LinSolver_ (and not an extension of it)
FUNCTION IsNative(obj) RESULT(ans)
  CLASS(AbstractLinSolver_), INTENT(IN) :: obj
  !! linear solver
  LOGICAL(LGT) :: ans
  !! true for a LinSolver_

  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (LinSolver_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsNative

! True if obj is a LinSolverLis_
FUNCTION IsLis(obj) RESULT(ans)
  CLASS(AbstractLinSolver_), INTENT(IN) :: obj
  !! linear solver
  LOGICAL(LGT) :: ans
  !! true for a LinSolverLis_

  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (LinSolverLis_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsLis

END PROGRAM main
