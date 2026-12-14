!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Import a block matrix field with explicit column FEDOFs
!
! A block matrix field initiated from the vector field v is exported to
! the group "/K" of an HDF5 file (Export of MatrixField_).
!
!- Test 1: Import with rowFedof, rowGeoFedof, colFedof and colGeoFedof.
!  The row and column FEDOF pointers point to the given FEDOFs, and the
!  imported field has the same values as obj.
!- Test 2: the imported field is exported again to "/K2" and imported
!  once more. The second import gives the same values (round trip).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixField_Class, ONLY: BlockMatrixField_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixField_test.toml"
CHARACTER(*), PARAMETER :: filename = "./Import_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: v
TYPE(BlockMatrixField_) :: obj, obj2, obj3
TYPE(HDF5File_) :: h5
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL v%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")
CALL obj%Initiate(obj2=v)
DO ii = 1, SIZE(obj%mat%A)
  obj%mat%A(ii) = REAL(2 * ii, DFP)
END DO

CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()
CALL obj%Export(hdf5=h5, group="/K")
CALL h5%DEALLOCATE()

! Test 1: Import with explicit row and column FEDOFs
BLOCK
  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj2%Import(hdf5=h5, group="/K", rowFedof=fedof, &
                   rowGeoFedof=geofedof, colFedof=fedof, &
                   colGeoFedof=geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj2%IsInitiated(), "Import: IsInitiated")
  CALL OK(ALL(obj2%SHAPE() .EQ. [12, 12]), "Import: shape")
  CALL OK(ALL(ABS(obj2%mat%A - obj%mat%A) .LT. tol), "Import: values")
  CALL OK(ASSOCIATED(obj2%rowFedof, fedof), "Import: rowFedof")
  CALL OK(ASSOCIATED(obj2%colFedof, fedof), "Import: colFedof")
  CALL OK(ASSOCIATED(obj2%rowGeoFedof, geofedof), "Import: rowGeoFedof")
  CALL OK(ASSOCIATED(obj2%colGeoFedof, geofedof), "Import: colGeoFedof")
  CALL OK(SIZE(obj2%colFedofs) .EQ. 1, "Import: SIZE(colFedofs) = 1")
  CALL OK(ASSOCIATED(obj2%colFedofs(1)%ptr, fedof), &
          "Import: colFedofs(1)")
END BLOCK

! Test 2: export the imported field and import it again
BLOCK
  CALL h5%Initiate(filename=filename, mode="WRITE")
  CALL h5%OPEN()
  CALL obj2%Export(hdf5=h5, group="/K2")
  CALL h5%DEALLOCATE()

  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj3%Import(hdf5=h5, group="/K2", rowFedof=fedof, &
                   rowGeoFedof=geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj3%IsInitiated(), "round trip: IsInitiated")
  CALL OK(obj3%GetName() .EQ. "v", "round trip: name")
  CALL OK(obj3%mat%csr%nnz .EQ. 112, "round trip: nnz")
  CALL OK(ALL(obj3%mat%csr%JA .EQ. obj%mat%csr%JA), &
          "round trip: sparsity")
  CALL OK(ALL(ABS(obj3%mat%A - obj%mat%A) .LT. tol), &
          "round trip: values")
END BLOCK

CALL obj3%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL v%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
