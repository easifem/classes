!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write and read a character matrix
!
! HDF5WriteMatrix writes a character matrix as a rank-2 String dataset.
! Trailing blanks of each value are removed. HDF5ReadMatrix reads it back
! into a character matrix.
!
! Test 2 fails at present: HDF5ReadCharMatrix keeps only the first
! character of each value (see the proposed issue in the results file).

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: HDF5ReadMatrix
  USE HDF5FileUtility, ONLY: HDF5WriteMatrix
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "HDF5WriteMatrix_test_1.h5"
  TYPE(HDF5File_) :: obj
  CHARACTER(4) :: tags(2, 2)

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  tags(1, 1) = "a"
  tags(2, 1) = "bb"
  tags(1, 2) = "ccc"
  tags(2, 2) = "dddd"

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL HDF5WriteMatrix(hdf5=obj, VALUE=tags, group="/field", &
                       fieldname="tags")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: read back as String, trailing blanks removed
  BLOCK
    TYPE(String), ALLOCATABLE :: sval(:, :)
    CALL obj%READ(dsetname="/field/tags", vals=sval)
    CALL OK(ALL(SHAPE(sval) .EQ. [2, 2]), "HDF5WriteMatrix: shape")
    CALL OK(sval(2, 1)%chars() .EQ. "bb" .AND. &
            sval(2, 2)%chars() .EQ. "dddd", "HDF5WriteMatrix: values")
  END BLOCK

  ! Test 2: read back with HDF5ReadMatrix
  BLOCK
    CHARACTER(:), ALLOCATABLE :: cval(:, :)
    CALL HDF5ReadMatrix(hdf5=obj, VALUE=cval, group="/field", &
                        fieldname="tags", check=math%yes)
    CALL OK(ALL(SHAPE(cval) .EQ. [2, 2]), "HDF5ReadMatrix char: shape")
    CALL OK(cval(2, 1) .EQ. "bb" .AND. cval(2, 2) .EQ. "dddd", &
            "HDF5ReadMatrix char: values")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
