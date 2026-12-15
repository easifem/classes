!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export and import an IntVector_
!
! ExportIntVector writes group/IntR0/tDimension and the active values
! group/IntR1/val. ImportIntVector reads them back and sets tsize and
! capacity.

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
  TYPE(IntVector_) :: vec, vec2, part, empty

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  vec%val = [3, 1, 4, 1, 5]
  vec%tsize = 5
  vec%capacity = 5

  ! two active values, the rest is unused capacity
  part%val = [7, 8, -1, -1]
  part%tsize = 2
  part%capacity = 4

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL ExportIntVector(obj=vec, hdf5=obj, group="/ivec")
  CALL ExportIntVector(obj=part, hdf5=obj, group="/part")
  CALL ExportIntVector(obj=empty, hdf5=obj, group="/empty")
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
    CALL OK(vec2%capacity .EQ. 5, "ImportIntVector: capacity")
  END BLOCK

  ! Test 3: only the active values are exported; vec2 gets a new size
  BLOCK
    CALL ImportIntVector(obj=vec2, hdf5=obj, group="/part")
    CALL OK(vec2%tsize .EQ. 2 .AND. SIZE(vec2%val) .EQ. 2, &
            "ImportIntVector: active values, tsize")
    CALL OK(ALL(vec2%val .EQ. [7, 8]), "ImportIntVector: active values")
  END BLOCK

  ! Test 4: a vector without values
  BLOCK
    CALL ImportIntVector(obj=vec2, hdf5=obj, group="/empty")
    CALL OK(vec2%tsize .EQ. 0 .AND. vec2%capacity .EQ. 0, &
            "ImportIntVector: empty, tsize and capacity")
    CALL OK(.NOT. ALLOCATED(vec2%val), "ImportIntVector: empty, val")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
