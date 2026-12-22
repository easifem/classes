!> author: Shion Shimizu
! date: 2026-12-16
! summary: Solve with SUPERLU and reuse the factors
!
! The 6 x 6 matrix A is the one of Solve_test_2: a unit element matrix on
! both elements of square_3x2.h5 plus 10 on the diagonal, then 10 is added
! to A(1,5). The table [superlu] of LinSolver_test.toml holds only engine
! and solverName. The right-hand side is always b = A x for a known x
! (easifem/classes#670).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinSolver_Class, ONLY: LinSolver_
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolver_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_), TARGET :: sol, rhs
TYPE(MatrixField_), TARGET :: amat
TYPE(LinSolver_) :: solver
REAL(DFP) :: x1(6), x2(6), ke(4, 4)
INTEGER(I4B) :: ii, ierr, nerr

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL sol%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=tomlFileName, tomlName="u")
CALL rhs%Initiate(NAME="rhs", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof)
CALL amat%Initiate(obj2=sol)

x1 = [(REAL(ii, DFP), ii=1, 6)]
x2 = [3.0_DFP, -1.0_DFP, 4.0_DFP, 1.0_DFP, -5.0_DFP, 9.0_DFP]
CALL SetMatrix()

CALL solver%ImportFromToml(filename=tomlFileName, tomlName="superlu")
CALL solver%Set(amat=amat)

! Test 1: the first solve factors the matrix
CALL OK(.NOT. solver%IsFactored(), "after Set: not factored")
CALL SetRHS(x1)
CALL CheckSolve(x1, "first solve")

! Test 2: another right-hand side, the factors are used again
CALL OK(solver%IsFactored(), "after solve: factored")
CALL SetRHS(x2)
CALL CheckSolve(x2, "second solve")

! Test 3: A becomes 2 A. With the old factors, (2 A) x = b gives 2 x, so
! this shows that Solve uses the factors again.
CALL amat%Scal(a=2.0_DFP)
CALL SetRHS(x1)
CALL CheckSolve(2.0_DFP * x1, "2 A, old factors")

! Test 4: after SetFactored(.FALSE.) Solve factors the new matrix
CALL solver%SetFactored(math%no)
CALL OK(.NOT. solver%IsFactored(), "SetFactored: not factored")
CALL CheckSolve(x1, "2 A, new factors")

! Test 5: a singular matrix gives ierr > 0. It raises an error only if the
! caller does not ask for ierr (easifem/classes#672).
CALL amat%Set(VALUE=0.0_DFP)
CALL solver%SetFactored(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL solver%Solve(sol=sol, rhs=rhs, ierr=ierr)
CALL OK(ierr .GT. 0, "singular matrix: ierr > 0")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
        "singular matrix, ierr: no error")
CALL OK(.NOT. solver%IsFactored(), "singular matrix: not factored")

CALL e%SetStopOnError(math%no)
CALL solver%Solve(sol=sol, rhs=rhs)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, "singular matrix: error")
CALL e%SetStopOnError(math%yes)

! Test 6: the solver works again with a regular matrix
CALL SetMatrix()
CALL SetRHS(x2)
CALL CheckSolve(x2, "regular matrix again")

! Test 7: Display, Set and DEALLOCATE
CALL solver%Display("solver with SUPERLU:")
CALL solver%Set(amat=amat)
CALL OK(.NOT. solver%IsFactored(), "Set again: not factored")
CALL solver%SetFactored(math%yes)
CALL solver%DEALLOCATE()
CALL OK(.NOT. solver%IsFactored(), "DEALLOCATE: not factored")

CALL amat%DEALLOCATE()
CALL rhs%DEALLOCATE()
CALL sol%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! A = unit element matrices + 10 I, then A(1,5) = A(1,5) + 10
SUBROUTINE SetMatrix()
  CALL amat%Set(VALUE=0.0_DFP)
  ke = 1.0_DFP
  CALL amat%Set(globalNode=[1, 5, 6, 4], islocal=math%yes, VALUE=ke, &
                storageFMT=TypeFieldOpt%storageFormatDOF, &
                addContribution=math%yes)
  CALL amat%Set(globalNode=[5, 2, 3, 6], islocal=math%yes, VALUE=ke, &
                storageFMT=TypeFieldOpt%storageFormatDOF, &
                addContribution=math%yes)
  DO ii = 1, 6
    CALL amat%Set(iNodeNum=ii, jNodeNum=ii, islocal=math%yes, idof=1, &
                  jdof=1, VALUE=10.0_DFP, addContribution=math%yes)
  END DO
  CALL amat%Set(iNodeNum=1, jNodeNum=5, islocal=math%yes, idof=1, jdof=1, &
                VALUE=10.0_DFP, addContribution=math%yes)
END SUBROUTINE SetMatrix

! rhs = A x
SUBROUTINE SetRHS(x)
  REAL(DFP), INTENT(IN) :: x(6)
  !! known solution

  REAL(DFP) :: b(6)

  CALL amat%Matvec(x=x, y=b)
  CALL rhs%SetMultiple(istart=1, iend=6, stride=1, VALUE=b)
END SUBROUTINE SetRHS

! Solve, then compare sol with x and check ierr, iter and IsFactored
SUBROUTINE CheckSolve(x, msg)
  REAL(DFP), INTENT(IN) :: x(6)
  !! expected solution
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the checks

  REAL(DFP) :: found(6)
  INTEGER(I4B) :: tsize, iter

  CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
  CALL solver%Solve(sol=sol, rhs=rhs)
  CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                       tsize=tsize)
  CALL solver%GetParam(ierr=ierr, iter=iter)
  CALL OK(ALL(ABS(found - x) .LT. tol), msg//": sol")
  CALL OK(ierr .EQ. 0 .AND. iter .EQ. 1, msg//": ierr = 0, iter = 1")
  CALL OK(solver%IsFactored(), msg//": factored")
END SUBROUTINE CheckSolve

END PROGRAM main
