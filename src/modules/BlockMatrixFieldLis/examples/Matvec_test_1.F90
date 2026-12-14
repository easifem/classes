!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Matrix vector multiplication of a LIS block matrix field
!
! A unit element matrix is assembled on both elements of square_3x2.h5,
! so A(i,j) is the number of elements that share nodes i and j. Then 10
! is added to A(1,5) to make A unsymmetric. The LIS matrix uses the
! same values. With the LIS scalar field u = 1:
!
!- w = A u       = [14, 4, 4, 4, 8, 8]
!- w = A^T u     = [4, 4, 4, 4, 18, 8]
!- w = w + 2 A u when addContribution = .TRUE. and scale = 2
!- w = 2 A u     when scale = 2

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: ax(6) = [14.0_DFP, 4.0_DFP, 4.0_DFP, 4.0_DFP, &
                                 8.0_DFP, 8.0_DFP]
REAL(DFP), PARAMETER :: atx(6) = [4.0_DFP, 4.0_DFP, 4.0_DFP, 4.0_DFP, &
                                  18.0_DFP, 8.0_DFP]
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u, w
TYPE(BlockMatrixFieldLis_) :: obj
REAL(DFP) :: ke(4, 4)

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%Initiate(NAME="w", engine="LIS_OMP", fedof=fedof, &
                geofedof=geofedof)
CALL obj%Initiate(obj2=u)

CALL obj%Set(VALUE=0.0_DFP)
ke = 1.0_DFP
CALL obj%Set(globalNode=[1, 5, 6, 4], islocal=math%yes, VALUE=ke, &
             storageFMT=TypeFieldOpt%storageFormatDOF, &
             addContribution=math%yes)
CALL obj%Set(globalNode=[5, 2, 3, 6], islocal=math%yes, VALUE=ke, &
             storageFMT=TypeFieldOpt%storageFormatDOF, &
             addContribution=math%yes)
CALL obj%Set(iNodeNum=1, jNodeNum=5, islocal=math%yes, idof=1, jdof=1, &
             VALUE=10.0_DFP, addContribution=math%yes)
CALL u%Set(VALUE=1.0_DFP)

! Test 1: w = A u
BLOCK
  CALL obj%Matvec(x=u, y=w)
  CALL OK(ALL(ABS(GetValues(w) - ax) .LT. tol), "w = A u")
END BLOCK

! Test 2: w = A^T u
BLOCK
  CALL obj%Matvec(x=u, y=w, isTranspose=math%yes)
  CALL OK(ALL(ABS(GetValues(w) - atx) .LT. tol), "w = A^T u")
END BLOCK

! Test 3: w = w + 2 A u
BLOCK
  CALL w%Set(VALUE=1.0_DFP)
  CALL obj%Matvec(x=u, y=w, addContribution=math%yes, scale=2.0_DFP)
  CALL OK(ALL(ABS(GetValues(w) - (1.0_DFP + 2.0_DFP * ax)) .LT. tol), &
          "w = w + 2 A u")
END BLOCK

! Test 4: w = 2 A u (scale without addContribution)
BLOCK
  CALL w%Set(VALUE=1.0_DFP)
  CALL obj%Matvec(x=u, y=w, scale=2.0_DFP)
  CALL OK(ALL(ABS(GetValues(w) - 2.0_DFP * ax) .LT. tol), "w = 2 A u")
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

  INTEGER(I4B) :: ii

  DO ii = 1, 6
    CALL fld%Get(VALUE=ans(ii), globalNode=ii, islocal=math%yes)
  END DO
END FUNCTION GetValues

END PROGRAM main
