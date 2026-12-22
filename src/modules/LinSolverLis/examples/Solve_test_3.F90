!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Solve of LIS returns the code, the iterations and the residual
!
! The matrix A (6 x 6) is a unit element matrix on both elements of
! square_3x2.h5 plus different values on the diagonal. The exact solution
! is x = [1, 2, 3, 4, 5, 6] and the right-hand side is b = A x.
!
! The solvers "cg" and "gmres" of LinSolverLis_test.toml first stop after
! one iteration, and then converge (easifem/classes#1324).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinSolverLis_Class, ONLY: LinSolverLis_
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolverLis_test.toml"
REAL(DFP), PARAMETER :: diag(6) = [10.0_DFP, 50.0_DFP, 5.0_DFP, &
                                   200.0_DFP, 20.0_DFP, 2.0_DFP]
INTEGER(I4B), PARAMETER :: maxIterCode = 4
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: xexact(6) = [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                                     4.0_DFP, 5.0_DFP, 6.0_DFP]
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: x, b
TYPE(MatrixFieldLis_), TARGET :: amat
TYPE(LinSolverLis_) :: solver
REAL(DFP) :: ke(4, 4)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL b%Initiate(name="b", engine="LIS_OMP", fedof=fedof, &
                geofedof=geofedof)
CALL amat%Initiate(obj2=x)

! A = sum of unit element matrices + diagonal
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
                jdof=1, VALUE=diag(ii), addContribution=math%yes)
END DO

! b = A xexact
CALL x%Set(globalNode=[1, 2, 3, 4, 5, 6], islocal=math%yes, &
           VALUE=xexact)
CALL amat%Matvec(x=x, y=b)

CALL CheckLimit("cg")
CALL CheckLimit("gmres")

CALL amat%DEALLOCATE()
CALL b%DEALLOCATE()
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

! One iteration is not enough, then the solver of table tomlName converges
SUBROUTINE CheckLimit(tomlName)
  CHARACTER(*), INTENT(IN) :: tomlName
  !! name of the solver table in the toml file

  REAL(DFP) :: normRes
  INTEGER(I4B) :: ierr, iter, nerr

  ! LIS reads maxIter in Initiate
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName=tomlName)
  CALL solver%SetParam(maxIter=1_I4B)
  CALL solver%Initiate()
  CALL solver%Set(amat=amat)
  nerr = e%GetCounter(EXCEPTION_ERROR)

  ! the caller asks for ierr
  CALL x%Set(VALUE=0.0_DFP)
  CALL solver%Solve(sol=x, rhs=b, ierr=ierr)
  CALL OK(ierr .EQ. maxIterCode, tomlName//": limit, ierr = 4")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          tomlName//": limit, no error with ierr")
  CALL OK(ANY(ABS(GetValues(x) - xexact) .GT. tol), &
          tomlName//": limit, not converged")
  CALL solver%GetParam(ierr=ierr, iter=iter, normRes=normRes)
  CALL OK(ierr .EQ. maxIterCode .AND. iter .GE. 1 .AND. normRes .GT. tol, &
          tomlName//": limit, GetParam")

  ! without ierr
  CALL e%SetStopOnError(math%no)
  CALL x%Set(VALUE=0.0_DFP)
  CALL solver%Solve(sol=x, rhs=b)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
          tomlName//": limit, error")
  CALL e%SetStopOnError(math%yes)
  CALL solver%DEALLOCATE()

  ! enough iterations
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName=tomlName)
  CALL solver%Set(amat=amat)
  CALL x%Set(VALUE=0.0_DFP)
  CALL solver%Solve(sol=x, rhs=b, ierr=ierr)
  CALL solver%GetParam(iter=iter, normRes=normRes)
  CALL OK(ierr .EQ. 0 .AND. ALL(ABS(GetValues(x) - xexact) .LT. tol), &
          tomlName//": converged, ierr = 0")
  CALL OK(iter .GT. 1 .AND. normRes .LT. tol, &
          tomlName//": converged, GetParam")
  CALL solver%DEALLOCATE()
END SUBROUTINE CheckLimit

! Values of a field at the nodes 1, ..., 6
FUNCTION GetValues(fld) RESULT(ans)
  TYPE(ScalarFieldLis_), INTENT(INOUT) :: fld
  REAL(DFP) :: ans(6)

  INTEGER(I4B) :: jj

  DO jj = 1, 6
    CALL fld%Get(VALUE=ans(jj), globalNode=jj, islocal=math%yes)
  END DO
END FUNCTION GetValues

END PROGRAM main
