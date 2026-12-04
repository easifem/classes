!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Apply Dirichlet boundary conditions to a LIS matrix field
!
! A unit element matrix is assembled on both elements of square_3x2.h5.
! Nodes 1 and 2 are Dirichlet nodes, dbcPtrs = [1, 2]. The LIS field x
! holds x(i) = i.
!
!- ApplyDirichletBC(dbcPtrs) stores the columns dbcPtrs of A in a
!  submatrix S, which also gets a LIS matrix. Then it sets the rows and
!  columns dbcPtrs of A to zero and their diagonal entries to one.
!- ApplyDirichletBCToRHS(x, y, scale, addContribution) computes
!  y = y + scale * S x, the RHS correction -A(:, dbc) u_dbc.
!- Without addContribution it computes y = S x.
!- With isTranspose = .TRUE. it uses S^T. Only the columns 1 and 2 of S
!  are nonzero, so S^T x = [16, 16, 0, 0, 0, 0].

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: rhs(6) = [1.0_DFP, 2.0_DFP, 2.0_DFP, 1.0_DFP, &
                                  3.0_DFP, 3.0_DFP]
!! S x, the sum of the columns 1 and 2 of A, times x(1) = 1 and x(2) = 2
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: x, y
TYPE(MatrixFieldLis_) :: obj
REAL(DFP) :: ke(4, 4)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL y%Initiate(NAME="y", engine="LIS_OMP", fedof=fedof, &
                geofedof=geofedof)
CALL obj%Initiate(obj2=x)
DO ii = 1, 6
  CALL x%Set(globalNode=ii, islocal=math%yes, VALUE=REAL(ii, DFP))
END DO

CALL obj%Set(VALUE=0.0_DFP)
ke = 1.0_DFP
CALL obj%Set(globalNode=[1, 5, 6, 4], islocal=math%yes, VALUE=ke, &
             storageFMT=TypeFieldOpt%storageFormatDOF, &
             addContribution=math%yes)
CALL obj%Set(globalNode=[5, 2, 3, 6], islocal=math%yes, VALUE=ke, &
             storageFMT=TypeFieldOpt%storageFormatDOF, &
             addContribution=math%yes)

! Test 1: apply DBC to the matrix
BLOCK
  REAL(DFP) :: val

  CALL obj%ApplyDirichletBC(dbcPtrs=[1, 2])
  CALL OK(obj%IsSubmatInitiated(), "IsSubmatInitiated")
  CALL OK(obj%submat_lis_ptr .NE. 0, "LIS submatrix is created")
  CALL obj%Get(iNodeNum=1, jNodeNum=1, islocal=math%yes, idof=1, &
               jdof=1, VALUE=val)
  CALL OK(ABS(val - 1.0_DFP) .LT. tol, "diagonal (1,1) = 1")
  CALL obj%Get(iNodeNum=5, jNodeNum=2, islocal=math%yes, idof=1, &
               jdof=1, VALUE=val)
  CALL OK(ABS(val) .LT. tol, "column 2 is zero: (5,2) = 0")
END BLOCK

! Test 2: RHS correction y = 0 - S x
BLOCK
  CALL y%Set(VALUE=0.0_DFP)
  CALL obj%ApplyDirichletBCToRHS(x=x, y=y, scale=-1.0_DFP, &
                                 addContribution=math%yes)
  CALL OK(ALL(ABS(GetValues(y) + rhs) .LT. tol), &
          "ApplyDirichletBCToRHS: y = y - S x")
END BLOCK

! Test 3: y = S x without addContribution
BLOCK
  CALL y%Set(VALUE=0.0_DFP)
  CALL obj%ApplyDirichletBCToRHS(x=x, y=y)
  CALL OK(ALL(ABS(GetValues(y) - rhs) .LT. tol), &
          "ApplyDirichletBCToRHS: y = S x")
END BLOCK

! Test 4: y = 2 S^T x
BLOCK
  REAL(DFP), PARAMETER :: stx(6) = [16.0_DFP, 16.0_DFP, 0.0_DFP, &
                                    0.0_DFP, 0.0_DFP, 0.0_DFP]

  CALL y%Set(VALUE=1.0_DFP)
  CALL obj%ApplyDirichletBCToRHS(x=x, y=y, isTranspose=math%yes, &
                                 scale=2.0_DFP)
  CALL OK(ALL(ABS(GetValues(y) - 2.0_DFP * stx) .LT. tol), &
          "ApplyDirichletBCToRHS: y = 2 S^T x")
END BLOCK

CALL obj%DEALLOCATE()
CALL y%DEALLOCATE()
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

  INTEGER(I4B) :: ii

  DO ii = 1, 6
    CALL fld%Get(VALUE=ans(ii), globalNode=ii, islocal=math%yes)
  END DO
END FUNCTION GetValues

END PROGRAM main
