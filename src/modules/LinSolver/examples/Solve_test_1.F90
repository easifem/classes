!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Solve a symmetric positive definite system with CG
!
! A 6 x 6 matrix is assembled on square_3x2.h5: a unit element matrix on
! both elements plus 10 on the diagonal, so A is symmetric positive
! definite. The right-hand side is b = A x with x = [1, ..., 6]. The
! linear solver reads the CG options from the [cg] table of
! LinSolver_test.toml, Set gives it the matrix and Solve finds x.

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
TYPE(LinSolver_) :: solver
REAL(DFP) :: xexact(6), b(6), found(6), ke(4, 4)
INTEGER(I4B) :: ii, tsize, ierr, iter

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL sol%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=tomlFileName, tomlName="u")
CALL rhs%Initiate(NAME="rhs", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof)
CALL amat%Initiate(obj2=sol)

! A = unit element matrices + 10 I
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

! b = A x
xexact = [(REAL(ii, DFP), ii=1, 6)]
CALL amat%Matvec(x=xexact, y=b)
CALL rhs%SetMultiple(istart=1, iend=6, stride=1, VALUE=b)
CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)

CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cg")
CALL solver%Set(amat=amat)

! Test 1: Solve gives x
CALL solver%Solve(sol=sol, rhs=rhs)
CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, tsize=tsize)
CALL OK(ALL(ABS(found - xexact) .LT. tol), "CG: sol = x")

! Test 2: the solver reports success and the number of matvecs
CALL solver%GetParam(ierr=ierr, iter=iter)
CALL OK(ierr .EQ. 0, "CG: ierr = 0")
CALL OK(iter .GT. 0, "CG: iter > 0")

! Test 3: the solver can be used again, A y = 2 b gives y = 2 x
CALL rhs%SetMultiple(istart=1, iend=6, stride=1, VALUE=2.0_DFP * b)
CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
CALL solver%Solve(sol=sol, rhs=rhs)
CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, tsize=tsize)
CALL OK(ALL(ABS(found - 2.0_DFP * xexact) .LT. tol), "CG: second Solve")

CALL solver%DEALLOCATE()
CALL amat%DEALLOCATE()
CALL rhs%DEALLOCATE()
CALL sol%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
