!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the physical groups, in total or by dimension
!
! getTotalPhysicalEntities without `dim` returns the number of all
! physical groups. With `dim`, it returns the number of groups whose
! dimension is in `dim`. The test file has 1 point, 2 curve,
! 2 surface and 1 volume group.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: total number of groups
BLOCK
  CALL OK(obj%getTotalPhysicalEntities() .EQ. 6, &
          "getTotalPhysicalEntities: all groups")
END BLOCK

! Test 2: groups of one dimension
BLOCK
  CALL OK(obj%getTotalPhysicalEntities([0]) .EQ. 1, &
          "getTotalPhysicalEntities: points")
  CALL OK(obj%getTotalPhysicalEntities([1]) .EQ. 2, &
          "getTotalPhysicalEntities: curves")
  CALL OK(obj%getTotalPhysicalEntities([2]) .EQ. 2, &
          "getTotalPhysicalEntities: surfaces")
  CALL OK(obj%getTotalPhysicalEntities([3]) .EQ. 1, &
          "getTotalPhysicalEntities: volumes")
END BLOCK

! Test 3: groups of several dimensions; other values are ignored
BLOCK
  CALL OK(obj%getTotalPhysicalEntities([0, 1]) .EQ. 3, &
          "getTotalPhysicalEntities: points and curves")
  CALL OK(obj%getTotalPhysicalEntities([1, 2, 3]) .EQ. 5, &
          "getTotalPhysicalEntities: curves, surfaces, volumes")
  CALL OK(obj%getTotalPhysicalEntities([4]) .EQ. 0, &
          "getTotalPhysicalEntities: dim 4 gives 0")
END BLOCK

! Test 4: an empty object has no groups
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%getTotalPhysicalEntities() .EQ. 0, &
          "getTotalPhysicalEntities: empty object")
  CALL OK(obj%getTotalPhysicalEntities([0, 1, 2, 3]) .EQ. 0, &
          "getTotalPhysicalEntities: empty object, all dims")
END BLOCK

END PROGRAM main
