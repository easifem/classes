!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export a LIS block matrix field to HDF5 and import it back
!
! Export writes the data of the matrix field to the group "/K" of an
! HDF5 file. It also writes the zero-based LIS arrays to "/K/lis_ia"
! and "/K/lis_ja". Import reads the matrix field into another LIS
! block matrix field that uses the same FEDOF, and creates its LIS
! matrix.
!
! Both matrices then have the same shape, sparsity and values. The
! imported LIS matrix gives the same product w = A u.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixFieldLis_test.toml"
CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u, w1, w2
TYPE(BlockMatrixFieldLis_) :: obj, obj2
TYPE(HDF5File_) :: h5
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w1%Initiate(NAME="w1", engine="LIS_OMP", fedof=fedof, &
                 geofedof=geofedof)
CALL w2%Initiate(NAME="w2", engine="LIS_OMP", fedof=fedof, &
                 geofedof=geofedof)
CALL obj%Initiate(obj2=u)
DO ii = 1, SIZE(obj%mat%A)
  obj%mat%A(ii) = REAL(ii, DFP)
END DO

! Test 1: Export writes the matrix field and the LIS arrays
BLOCK
  LOGICAL(LGT) :: isok

  CALL h5%Initiate(filename=filename, mode="NEW")
  CALL h5%OPEN()
  CALL obj%Export(hdf5=h5, group="/K")
  isok = h5%PathExists("/K/mat")
  CALL OK(isok, "Export: mat")
  isok = h5%PathExists("/K/lis_ia") .AND. h5%PathExists("/K/lis_ja")
  CALL OK(isok, "Export: lis_ia and lis_ja")
  CALL h5%DEALLOCATE()
END BLOCK

! Test 2: Import gives the same matrix
BLOCK
  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj2%Import(hdf5=h5, group="/K", rowFedof=fedof, &
                   rowGeoFedof=geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj2%IsInitiated(), "Import: IsInitiated")
  CALL OK(obj2%GetEngineName() .EQ. "LIS_OMP", "Import: engine")
  CALL OK(ALL(obj2%SHAPE() .EQ. [6, 6]), "Import: shape")
  CALL OK(ALL(obj2%mat%csr%JA .EQ. obj%mat%csr%JA), "Import: sparsity")
  CALL OK(ALL(ABS(obj2%mat%A - obj%mat%A) .LT. tol), "Import: values")
  CALL OK(ALL(obj2%lis_ia .EQ. obj%lis_ia), "Import: lis_ia")
  CALL OK(ALL(obj2%lis_ja .EQ. obj%lis_ja), "Import: lis_ja")
  CALL OK(lis_matrix_is_null(obj2%lis_ptr) .EQ. LIS_FALSE, &
          "Import: LIS matrix is created")
END BLOCK

! Test 3: the imported LIS matrix gives the same product
BLOCK
  REAL(DFP) :: v1, v2
  LOGICAL(LGT) :: isok

  CALL u%Set(VALUE=1.0_DFP)
  CALL obj%Matvec(x=u, y=w1)
  CALL obj2%Matvec(x=u, y=w2)
  isok = .TRUE.
  DO ii = 1, 6
    CALL w1%Get(VALUE=v1, globalNode=ii, islocal=math%yes)
    CALL w2%Get(VALUE=v2, globalNode=ii, islocal=math%yes)
    isok = isok .AND. ABS(v1 - v2) .LT. tol
  END DO
  CALL OK(isok, "Import: Matvec")
END BLOCK

CALL obj2%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL w2%DEALLOCATE()
CALL w1%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
