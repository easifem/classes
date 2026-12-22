!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Exact convergence of the GMRES type solvers is a success
!
! The 6 x 6 matrix is 10 I, as if all degrees of freedom had a Dirichlet
! condition. Then one iteration gives the exact solution, and the solver
! finds no new direction. This is not a break-down
! (easifem/classes#672). Solve without ierr stops the program on a failure,
! so it is used here too.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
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
REAL(DFP) :: xexact(6), b(6)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL sol%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                        filename=tomlFileName, tomlName="u")
CALL rhs%Initiate(NAME="rhs", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof)
CALL amat%Initiate(obj2=sol)
xexact = [(REAL(ii, DFP), ii=1, 6)]

! A = 10 I, b = A x
CALL amat%Set(VALUE=0.0_DFP)
DO ii = 1, 6
  CALL amat%Set(iNodeNum=ii, jNodeNum=ii, islocal=math%yes, idof=1, &
                jdof=1, VALUE=10.0_DFP, addContribution=math%yes)
END DO
CALL amat%Matvec(x=xexact, y=b)
CALL rhs%SetMultiple(istart=1, iend=6, stride=1, VALUE=b)

CALL CheckExact("gmres")
CALL CheckExact("fgmres")
CALL CheckExact("dqgmres")
CALL CheckExact("fom")

CALL amat%DEALLOCATE()
CALL rhs%DEALLOCATE()
CALL sol%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Solve from zero, then from the solution
SUBROUTINE CheckExact(tomlName)
  CHARACTER(*), INTENT(IN) :: tomlName
  !! name of the solver table in the toml file

  TYPE(LinSolver_) :: solver
  REAL(DFP) :: found(6)
  INTEGER(I4B) :: tsize, ierr

  CALL solver%ImportFromToml(filename=tomlFileName, tomlName=tomlName)
  CALL solver%Set(amat=amat)

  CALL sol%SetMultiple(istart=1, iend=6, stride=1, VALUE=0.0_DFP)
  CALL solver%Solve(sol=sol, rhs=rhs, ierr=ierr)
  CALL sol%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                       tsize=tsize)
  CALL OK(ierr .EQ. 0, tomlName//": ierr = 0")
  CALL OK(ALL(ABS(found - xexact) .LT. tol), tomlName//": solution")

  CALL solver%Solve(sol=sol, rhs=rhs)
  CALL solver%GetParam(ierr=ierr)
  CALL OK(ierr .EQ. 0, tomlName//": start from the solution")
  CALL solver%DEALLOCATE()
END SUBROUTINE CheckExact

END PROGRAM main
