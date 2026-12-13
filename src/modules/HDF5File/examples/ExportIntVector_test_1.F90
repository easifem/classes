!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export and import an IntVector_
!
! ExportIntVector writes group/tDimension and group/Val. ImportIntVector
! reads them back.
!
! The check of tsize in test 2 fails at present: tsize and capacity are
! not exported, so the imported vector has tsize 0 (see the proposed
! issue in the results file).

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: IntVector_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: ExportIntVector
  USE HDF5FileUtility, ONLY: ImportIntVector
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ExportIntVector_test_1.h5"
  TYPE(HDF5File_) :: obj
  TYPE(IntVector_) :: vec, vec2

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  vec%val = [3, 1, 4, 1, 5]
  vec%tsize = 5
  vec%capacity = 5

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL ExportIntVector(obj=vec, hdf5=obj, group="/ivec")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: import gives the same values
  BLOCK
    CALL ImportIntVector(obj=vec2, hdf5=obj, group="/ivec")
    CALL OK(vec2%tDimension .EQ. 1, "ImportIntVector: tDimension")
    CALL OK(ALL(vec2%val .EQ. vec%val), "ImportIntVector: values")
  END BLOCK

  ! Test 2: the number of values of the imported vector
  BLOCK
    CALL OK(vec2%tsize .EQ. 5, "ImportIntVector: tsize")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
