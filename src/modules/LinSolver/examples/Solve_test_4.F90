!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve an unsymmetric system with the other Krylov solvers
!
! A 6 x 6 matrix is assembled on square_3x2.h5: a unit element matrix on
! both elements plus 10 on the diagonal, then 10 is added to A(1,5), so
! A is not symmetric. The right-hand side is b = A x with
! x = [1, ..., 6]. Each solver reads its options from a table of
! LinSolver_test.toml ([cgnr], [bicg], [dbicg], [fom], [fgmres],
! [dqgmres]) and solves from a zero initial guess. Solve_test_1 and
! Solve_test_2 test the other Krylov solvers.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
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
REAL(DFP) :: xexact(6), b(6), ke(4, 4)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL sol%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=tomlFileName, tomlName="u")
CALL rhs%Initiate(NAME="rhs", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof)
CALL amat%Initiate(obj2=sol)

! A = unit element matrices + 10 I, then A(1,5) = A(1,5) + 10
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

! b = A x
xexact = [(REAL(ii, DFP), ii=1, 6)]
CALL amat%Matvec(x=xexact, y=b)
CALL rhs%SetMultiple(istart=1, iend=6, stride=1, VALUE=b)

! Test 1: CGNR
CALL CheckSolver("cgnr")

! Test 2: BICG
CALL CheckSolver("bicg")

! Test 3: DBICG
CALL CheckSolver("dbicg")

! Test 4: FOM
CALL CheckSolver("fom")

! Test 5: FGMRES
CALL CheckSolver("fgmres")

! Test 6: DQGMRES
CALL CheckSolver("dqgmres")

CALL amat%DEALLOCATE()
CALL rhs%DEALLOCATE()
CALL sol%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Solve A sol = rhs from sol = 0 with the solver of table tomlName
SUBROUTINE CheckSolver(tomlName)
  CHARACTER(*), INTENT(IN) :: tomlName
  !! name of the solver table in the toml file

  TYPE(LinSolver_) :: solver
  REAL(DFP) :: found(6)
  INTEGER(I4B) :: tsize, ierr

  CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName=tomlName)
  CALL solver%Set(amat=amat)
  CALL solver%Solve(sol=sol, rhs=rhs)
  CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                       tsize=tsize)
  CALL solver%GetParam(ierr=ierr)
  CALL OK(ALL(ABS(found - xexact) .LT. tol) .AND. ierr .EQ. 0, &
          tomlName//": sol = x")
  CALL solver%DEALLOCATE()
END SUBROUTINE CheckSolver

END PROGRAM main
