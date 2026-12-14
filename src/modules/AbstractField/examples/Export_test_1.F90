!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Export the data common to all fields to an HDF5 file
!
! AbstractFieldExport writes the data of AbstractField_ in group:
! Bool0/isInit, IntR0/<fieldType, comm, ...> and StringR0/<name,
! engine>. A field that is not initiated writes nothing. ScalarField_
! is the concrete field.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldExport
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE ScalarField_Class, ONLY: ScalarField_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Export_test_1.h5"
TYPE(ScalarField_) :: x, y
TYPE(HDF5File_) :: h5
INTEGER(I4B) :: ival
TYPE(String) :: sval

CALL e%SetQuietMode(math%yes)

CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                           fieldType=TypeField%constant, comm=2, &
                           local_n=5, global_n=7)

CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()
CALL AbstractFieldExport(obj=x, hdf5=h5, group="/x")
! y is not initiated: nothing is written
CALL AbstractFieldExport(obj=y, hdf5=h5, group="/y")
CALL h5%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()

! Test 1: the datasets exist
BLOCK
  CALL OK(h5%PathExists("/x/Bool0/isInit"), "Export: isInit")
  CALL OK(h5%PathExists("/x/IntR0/fieldType"), "Export: fieldType")
  CALL OK(h5%PathExists("/x/IntR0/numProcs"), "Export: numProcs")
  CALL OK(h5%PathExists("/x/IntR0/lis_ptr"), "Export: lis_ptr")
  CALL OK(h5%PathExists("/x/StringR0/name"), "Export: name")
  CALL OK(h5%PathExists("/x/StringR0/engine"), "Export: engine")
END BLOCK

! Test 2: the values in the file
BLOCK
  CALL h5%READ(dsetname="/x/IntR0/fieldType", vals=ival)
  CALL OK(ival .EQ. TypeField%constant, "Export: fieldType value")
  CALL h5%READ(dsetname="/x/IntR0/local_n", vals=ival)
  CALL OK(ival .EQ. 5, "Export: local_n value")
  CALL h5%READ(dsetname="/x/IntR0/global_n", vals=ival)
  CALL OK(ival .EQ. 7, "Export: global_n value")
  CALL h5%READ(dsetname="/x/IntR0/lis_ptr", vals=ival)
  CALL OK(ival .EQ. 0, "Export: lis_ptr is written as 0")
  CALL h5%READ(dsetname="/x/StringR0/name", vals=sval)
  CALL OK(sval%chars() .EQ. "u", "Export: name value")
END BLOCK

! Test 3: a field that is not initiated writes nothing
BLOCK
  CALL OK(.NOT. h5%PathExists("/y"), "Export: not initiated")
END BLOCK

CALL h5%DEALLOCATE()
CALL AbstractFieldDeallocate(x)
END PROGRAM main
