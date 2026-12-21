!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve reports the iteration limit
!
! The 6 x 6 matrix is a unit element matrix on both elements of
! square_3x2.h5 plus different values on the diagonal. The solvers
! [cg_limit] and [bicgstab_limit] of LinSolver_test.toml stop after two
! matrix-vector products, which is too early. Solve must raise an error,
! and ierr and iter must belong to this solve. CG hid the early stop
! before (easifem/classes#1321). With the argument ierr, Solve must raise
! no error (easifem/classes#672).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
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

REAL(DFP), PARAMETER :: diag(6) = [10.0_DFP, 50.0_DFP, 5.0_DFP, &
                                   200.0_DFP, 20.0_DFP, 2.0_DFP]
CHARACTER(*), PARAMETER :: tomlFileName = "LinSolver_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_), TARGET :: sol, rhs
TYPE(MatrixField_), TARGET :: amat
REAL(DFP) :: xexact(6), ke(4, 4)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL sol%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=tomlFileName, tomlName="u")
CALL rhs%Initiate(NAME="rhs", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof)
CALL amat%Initiate(obj2=sol)
xexact = [(REAL(ii, DFP), ii=1, 6)]
CALL SetSystem(diag)

! Test 1: CG
CALL CheckLimit("cg_limit")

! Test 2: BICGSTAB
CALL CheckLimit("bicgstab_limit")

CALL amat%DEALLOCATE()
CALL rhs%DEALLOCATE()
CALL sol%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! A = unit element matrices + diagonal, rhs = A xexact
SUBROUTINE SetSystem(diagonal)
  REAL(DFP), INTENT(IN) :: diagonal(6)
  !! values added to the diagonal

  REAL(DFP) :: b(6)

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
                  jdof=1, VALUE=diagonal(ii), addContribution=math%yes)
  END DO
  CALL amat%Matvec(x=xexact, y=b)
  CALL rhs%SetMultiple(istart=1, iend=6, stride=1, VALUE=b)
END SUBROUTINE SetSystem

! Solve with the solver of table tomlName, which stops too early
SUBROUTINE CheckLimit(tomlName)
  CHARACTER(*), INTENT(IN) :: tomlName
  !! name of the solver table in the toml file

  TYPE(LinSolver_) :: solver
  REAL(DFP) :: found(6), normRes
  INTEGER(I4B) :: tsize, ierr, iter, nerr

  CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName=tomlName)
  CALL solver%Set(amat=amat)

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL solver%Solve(sol=sol, rhs=rhs)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, tomlName//": error")
  CALL e%SetStopOnError(math%yes)

  CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                       tsize=tsize)
  CALL OK(ANY(ABS(found - xexact) .GT. tol), tomlName//": not converged")

  CALL solver%GetParam(ierr=ierr, iter=iter)
  CALL OK(ierr .EQ. -1, tomlName//": ierr = -1")
  CALL OK(iter .GE. 2, tomlName//": iter")

  ! the caller asks for ierr
  CALL solver%SetParam(ierr=0_I4B, iter=0_I4B, normRes=0.0_DFP)
  CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL solver%Solve(sol=sol, rhs=rhs, ierr=ierr)
  CALL OK(ierr .EQ. -1, tomlName//", ierr: ierr = -1")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          tomlName//", ierr: no error")
  CALL solver%GetParam(ierr=ierr, iter=iter, normRes=normRes)
  CALL OK(ierr .EQ. -1 .AND. iter .GE. 2 .AND. normRes .GT. tol, &
          tomlName//", ierr: GetParam")

  ! more iterations, the same solver converges. Initiate reads maxIter.
  CALL solver%SetParam(maxIter=200_I4B)
  CALL solver%Initiate()
  CALL solver%Set(amat=amat)
  CALL solver%Solve(sol=sol, rhs=rhs, ierr=ierr)
  CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                       tsize=tsize)
  CALL OK(ierr .EQ. 0 .AND. ALL(ABS(found - xexact) .LT. tol), &
          tomlName//", ierr: converges")
  CALL solver%DEALLOCATE()
END SUBROUTINE CheckLimit

END PROGRAM main
