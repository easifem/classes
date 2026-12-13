!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write and read a character vector
!
! HDF5WriteVector writes a character vector as a rank-1 String dataset.
! Trailing blanks of each value are removed. HDF5ReadVector reads it back
! into a character vector.
!
! Test 3 fails at present: HDF5ReadCharVector keeps only the first
! character of each value (see the proposed issue in the results file).

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5ReadVector
  USE HDF5FileUtility, ONLY: HDF5WriteVector
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5WriteVector_test_1.h5"
  TYPE(HDF5File_) :: obj
  CHARACTER(5) :: names(3)

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  names = [CHARACTER(5) :: "u", "vel", "press"]

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL HDF5WriteVector(hdf5=obj, VALUE=names, group="/field", &
                       fieldname="names")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: the dataset is a rank-1 String dataset
  BLOCK
    CALL OK(obj%GetDataType("/field/names") .EQ. "STR", &
            "HDF5WriteVector: string dataset")
  END BLOCK

  ! Test 2: read back as String, trailing blanks removed
  BLOCK
    TYPE(String), ALLOCATABLE :: sval(:)
    CALL obj%READ(dsetname="/field/names", vals=sval)
    CALL OK(SIZE(sval) .EQ. 3, "HDF5WriteVector: size")
    CALL OK(sval(1)%chars() .EQ. "u" .AND. sval(2)%chars() .EQ. "vel" &
            .AND. sval(3)%chars() .EQ. "press", "HDF5WriteVector: values")
  END BLOCK

  ! Test 3: read back with HDF5ReadVector
  BLOCK
    CHARACTER(:), ALLOCATABLE :: cval(:)
    CALL HDF5ReadVector(hdf5=obj, VALUE=cval, group="/field", &
                        fieldname="names", check=math%yes)
    CALL OK(SIZE(cval) .EQ. 3, "HDF5ReadVector char: size")
    CALL OK(cval(2) .EQ. "vel" .AND. cval(3) .EQ. "press", &
            "HDF5ReadVector char: values")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
