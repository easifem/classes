!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Add entity tags to a physical group and get them back
!
! AppendEntities adds entity tags to the end of the list of a physical
! group. getEntities returns that list. After Read, every list is
! empty.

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

! Test 1: the lists are empty after Read
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:)
  ans = obj%getEntities(indx=1)
  CALL OK(SIZE(ans) .EQ. 0, "getEntities: empty after Read")
END BLOCK

! Test 2: append twice to the same group
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:)

  CALL obj%AppendEntities(indx=4, entityTag=[7, 3])
  ans = obj%getEntities(indx=4)
  CALL OK(ALL(ans .EQ. [7, 3]), "AppendEntities: first append")

  CALL obj%AppendEntities(indx=4, entityTag=[11])
  ans = obj%getEntities(indx=4)
  CALL OK(SIZE(ans) .EQ. 3, "AppendEntities: size after 2 appends")
  CALL OK(ALL(ans .EQ. [7, 3, 11]), "AppendEntities: second append")
END BLOCK

! Test 3: other groups do not change
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:)
  ans = obj%getEntities(indx=5)
  CALL OK(SIZE(ans) .EQ. 0, "AppendEntities: other group is empty")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
