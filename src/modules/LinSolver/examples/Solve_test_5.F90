!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve builds the preconditioner from the options
!
! A 6 x 6 matrix is assembled on square_3x2.h5: a unit element matrix on
! both elements plus values on the diagonal. The right-hand side is
! b = A x with x = [1, ..., 6]. The preconditioners of LinSolver_test.toml
! drop no entries, so they are exact for the matrix they were built for,
! and the solver needs only a few products.
!
! For each method, the test solves with a first matrix, changes the
! matrix, solves with the old preconditioner, and solves again after
! SetFactored(.FALSE.) (easifem/classes#671).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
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

REAL(DFP), PARAMETER :: diag1(6) = 10.0_DFP
REAL(DFP), PARAMETER :: diag2(6) = [1.0_DFP, 50.0_DFP, 5.0_DFP, &
                                    200.0_DFP, 20.0_DFP, 2.0_DFP]
INTEGER(I4B), PARAMETER :: few = 5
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

! Test 1 to 5: Solve builds the preconditioner
CALL CheckPreconditioner("ilut")
CALL CheckPreconditioner("ilutp")
CALL CheckPreconditioner("ilud")
CALL CheckPreconditioner("iludp")
CALL CheckPreconditioner("iluk")

! Test 6: the options have no name, so the caller builds it
BLOCK
  TYPE(LinSolver_) :: solver
  INTEGER(I4B) :: iter1, iter2
  CALL SetSystem(diag1)
  CALL amat%SetPrecondition(name=TypePrecondOpt%ilut, lfil=6, &
                            droptol=0.0_DFP)
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName="caller")
  CALL solver%Set(amat=amat)
  CALL CheckSolve(solver, "caller: first solve", iter1)
  CALL OK(iter1 .LE. few, "caller: few products")

  ! Solve does not change the preconditioner of the caller
  CALL SetSystem(diag2)
  CALL solver%SetFactored(math%no)
  CALL CheckSolve(solver, "caller: second solve", iter2)
  CALL OK(iter2 .GT. few, "caller: old preconditioner")
  CALL solver%DEALLOCATE()
END BLOCK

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

! Two matrices with the solver of table tomlName
SUBROUTINE CheckPreconditioner(tomlName)
  CHARACTER(*), INTENT(IN) :: tomlName
  !! name of the solver table in the toml file

  TYPE(LinSolver_) :: solver
  INTEGER(I4B) :: iter

  CALL SetSystem(diag1)
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName=tomlName)
  CALL solver%Set(amat=amat)

  CALL CheckSolve(solver, tomlName//": first matrix", iter)
  CALL OK(amat%IsPreconditionSet(), tomlName//": preconditioner is built")
  CALL OK(iter .LE. few, tomlName//": few products")

  ! the preconditioner of the first matrix is not exact for the second
  CALL SetSystem(diag2)
  CALL CheckSolve(solver, tomlName//": old preconditioner", iter)
  CALL OK(iter .GT. few, tomlName//": more products")

  CALL solver%SetFactored(math%no)
  CALL CheckSolve(solver, tomlName//": new preconditioner", iter)
  CALL OK(iter .LE. few, tomlName//": few products again")

  CALL solver%DEALLOCATE()
END SUBROUTINE CheckPreconditioner

! Solve from sol = 0 and compare sol with xexact
SUBROUTINE CheckSolve(solver, msg, iter)
  TYPE(LinSolver_), INTENT(INOUT) :: solver
  !! linear solver
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check
  INTEGER(I4B), INTENT(OUT) :: iter
  !! number of matrix-vector products

  REAL(DFP) :: found(6)
  INTEGER(I4B) :: tsize, ierr

  CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
  CALL solver%Solve(sol=sol, rhs=rhs)
  CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                       tsize=tsize)
  CALL solver%GetParam(ierr=ierr, iter=iter)
  CALL OK(ALL(ABS(found - xexact) .LT. tol) .AND. ierr .EQ. 0, msg)
END SUBROUTINE CheckSolve

END PROGRAM main
