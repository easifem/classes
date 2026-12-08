!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Set and get a row with a LIS node field
!
! The matrix field obj is initiated from the scalar field u (6 x 6), and
! every nonzero entry is set to 1. Node 1 is connected to nodes 1, 4,
! 5, 6, so row 1 is [1, 0, 0, 1, 1, 1].
!
! The node field w is a LIS scalar field on the same FEDOF. Its values
! live in its LIS vector. SetRow and GetRow copy them through a buffer
! of obj.
!
!- SetRow(globalNode=5, nodeFieldVal=w) sets row 5 to the values of w.
!- GetRow(globalNode=1, nodeFieldVal=w) writes row 1 into w.
!- With scale = 2 and addContribution, GetRow adds 2 * row 1 to w.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: row1(6) = [1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
                                   1.0_DFP, 1.0_DFP]
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(ScalarFieldLis_) :: w
TYPE(MatrixField_) :: obj
REAL(DFP) :: vec(6)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%Initiate(NAME="w", engine="LIS_OMP", fedof=fedof, &
                geofedof=geofedof)
CALL obj%Initiate(obj2=u)
CALL obj%Set(VALUE=1.0_DFP)
vec = [(REAL(ii, DFP), ii=1, 6)]

! Test 1: set a row from a LIS node field
BLOCK
  REAL(DFP) :: row(6)

  DO ii = 1, 6
    CALL w%Set(globalNode=ii, islocal=math%yes, VALUE=vec(ii))
  END DO
  CALL obj%SetRow(globalNode=5, islocal=math%yes, idof=1, nodeFieldVal=w)
  CALL obj%GetRow(globalNode=5, islocal=math%yes, idof=1, VALUE=row)
  CALL OK(ALL(ABS(row - vec) .LT. tol), "SetRow: LIS nodeFieldVal")
END BLOCK

! Test 2: get a row into a LIS node field
BLOCK
  CALL obj%GetRow(globalNode=1, islocal=math%yes, idof=1, nodeFieldVal=w)
  CALL OK(ALL(ABS(GetValues(w) - row1) .LT. tol), &
          "GetRow: LIS nodeFieldVal")
END BLOCK

! Test 3: add 2 * row 1 to a LIS node field
BLOCK
  CALL w%Set(VALUE=1.0_DFP)
  CALL obj%GetRow(globalNode=1, islocal=math%yes, idof=1, nodeFieldVal=w, &
                  scale=2.0_DFP, addContribution=math%yes)
  CALL OK(ALL(ABS(GetValues(w) - (1.0_DFP + 2.0_DFP * row1)) .LT. tol), &
          "GetRow: LIS nodeFieldVal, add 2 * row")
END BLOCK

CALL obj%DEALLOCATE()
CALL w%DEALLOCATE()
CALL u%DEALLOCATE()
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
