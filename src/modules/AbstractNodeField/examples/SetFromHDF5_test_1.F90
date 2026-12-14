!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Set the values of a node field from an HDF5 file
!
! x (ScalarField_, six DOFs) is exported to an HDF5 file with Export.
! SetFromHDF5 reads back only the vector of values from the dataset
! group/RealVectorR0/realVec; the other data of the field are not
! changed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractNodeField_test.toml"
CHARACTER(*), PARAMETER :: h5FileName = "SetFromHDF5_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: x, y
TYPE(HDF5File_) :: h5
REAL(DFP) :: src(6), found(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL x%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL y%Initiate(NAME="y", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof)

src = [1.0_DFP, -2.0_DFP, 3.0_DFP, -4.0_DFP, 5.0_DFP, -6.0_DFP]
CALL x%SetMultiple(istart=1, iend=6, stride=1, VALUE=src)

CALL h5%Initiate(filename=h5FileName, mode="NEW")
CALL h5%OPEN()
CALL x%Export(hdf5=h5, group="/x")
CALL h5%DEALLOCATE()

! Test 1: read the values back into the same field
BLOCK
  CALL x%SetAll(VALUE=0.0_DFP)
  CALL h5%Initiate(filename=h5FileName, mode="READ")
  CALL h5%OPEN()
  CALL x%SetFromHDF5(hdf5=h5, group="/x")
  CALL h5%DEALLOCATE()
  CALL x%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "SetFromHDF5: same field")
  CALL OK(x%Size() .EQ. 6, "SetFromHDF5: Size unchanged")
END BLOCK

! Test 2: read the values into another field with the same DOFs
BLOCK
  CALL y%SetAll(VALUE=9.0_DFP)
  CALL h5%Initiate(filename=h5FileName, mode="READ")
  CALL h5%OPEN()
  CALL y%SetFromHDF5(hdf5=h5, group="/x")
  CALL h5%DEALLOCATE()
  CALL y%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "SetFromHDF5: other field")
  CALL OK(y%GetName() .EQ. "y", "SetFromHDF5: name unchanged")
END BLOCK

CALL y%DEALLOCATE()
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
