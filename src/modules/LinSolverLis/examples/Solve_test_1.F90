!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Solve a small system with the LIS linear solver
!
! A unit element matrix is assembled on both elements of square_3x2.h5
! and 10 is added to each diagonal entry, so A (6 x 6) is symmetric
! positive definite. The exact solution is x = [1, 2, 3, 4, 5, 6] and
! the right-hand side is b = A x, computed with Matvec.
!
! The solver reads its options from a TOML table (ImportFromToml calls
! Initiate), gets the matrix with Set(amat), and solves with
! Solve(sol, rhs):
!
!- Test 1: CG without preconditioner (table "cg"),
!- Test 2: GMRES with a Jacobi preconditioner (table "gmres").
!
! The LIS library is started by LisOmpEngine_%Initiate before any LIS
! object is made, and stopped after all of them are deallocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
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

! A = sum of unit element matrices + 10 I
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

! b = A xexact
CALL x%Set(globalNode=[1, 2, 3, 4, 5, 6], islocal=math%yes, &
           VALUE=xexact)
CALL amat%Matvec(x=x, y=b)

! Test 1: CG without preconditioner
BLOCK
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cg")
  CALL solver%Set(amat=amat)
  CALL x%Set(VALUE=0.0_DFP)
  CALL solver%Solve(sol=x, rhs=b)
  CALL OK(ALL(ABS(GetValues(x) - xexact) .LT. tol), "CG: A x = b")
  CALL solver%DEALLOCATE()
END BLOCK

! Test 2: GMRES with a Jacobi preconditioner
BLOCK
  CALL solver%ImportFromToml(filename=tomlFileName, tomlName="gmres")
  CALL solver%Set(amat=amat)
  CALL x%Set(VALUE=0.0_DFP)
  CALL solver%Solve(sol=x, rhs=b)
  CALL OK(ALL(ABS(GetValues(x) - xexact) .LT. tol), &
          "GMRES + Jacobi: A x = b")
  CALL solver%DEALLOCATE()
END BLOCK

CALL amat%DEALLOCATE()
CALL b%DEALLOCATE()
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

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
