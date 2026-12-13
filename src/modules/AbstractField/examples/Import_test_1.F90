!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Import the data common to all fields from an HDF5 file
!
! AbstractFieldImport reads the data written by AbstractFieldExport and
! sets isInit to true. Entries absent in the file are skipped, so the
! old values stay. ScalarField_ is the concrete field.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldExport
USE AbstractField_Class, ONLY: AbstractFieldImport
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE HDF5File_Class, ONLY: HDF5File_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Import_test_1.h5"
TYPE(ScalarField_) :: x, y, z
TYPE(HDF5File_) :: h5

CALL e%SetQuietMode(math%yes)

CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                           fieldType=TypeField%constant, comm=2, &
                           local_n=5, global_n=7)

CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()
CALL AbstractFieldExport(obj=x, hdf5=h5, group="/x")
CALL h5%WRITE(dsetname="/partial/IntR0/local_n", vals=9)
CALL h5%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()

! Test 1: a round trip through the file
BLOCK
  CALL AbstractFieldImport(obj=y, hdf5=h5, group="/x")
  CALL OK(y%IsInitiated(), "Import: IsInitiated")
  CALL OK(y%GetName() .EQ. "u", "Import: name")
  CALL OK(y%GetEngineName() .EQ. "NATIVE_SERIAL", "Import: engine")
  CALL OK(y%GetFieldType() .EQ. TypeField%constant, "Import: fieldType")
  CALL OK(y%GetComm() .EQ. 2, "Import: comm")
  CALL OK(y%GetLocal_n() .EQ. 5, "Import: local_n")
  CALL OK(y%GetGlobal_n() .EQ. 7, "Import: global_n")
END BLOCK

! Test 2: absent entries are skipped and the old values stay
BLOCK
  CALL AbstractFieldInitiate(obj=z, name="w", engine="NATIVE_SERIAL", &
                             global_n=3)
  CALL AbstractFieldImport(obj=z, hdf5=h5, group="/partial")
  CALL OK(z%GetLocal_n() .EQ. 9, "Import partial: local_n read")
  CALL OK(z%GetGlobal_n() .EQ. 3, "Import partial: global_n kept")
  CALL OK(z%GetName() .EQ. "w", "Import partial: name kept")
END BLOCK

CALL h5%DEALLOCATE()
CALL AbstractFieldDeallocate(x)
CALL AbstractFieldDeallocate(y)
CALL AbstractFieldDeallocate(z)
END PROGRAM main
