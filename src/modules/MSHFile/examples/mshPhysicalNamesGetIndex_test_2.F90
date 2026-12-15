!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Find the index of a physical group in an empty object
!
! An object holds no data before Read and after Deallocate. Then getIndex
! with dim and tag returns 0, and getIndex with dim and several tags
! returns one 0 per tag.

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

! Test 1: a new object
BLOCK
  INTEGER(I4B) :: indx(2)
  CALL OK(obj%getIndex(dim=1, tag=2) .EQ. 0, &
          "getIndex(dim, tag): new object")
  indx = obj%getIndex(dim=2, tag=[4, 5])
  CALL OK(ALL(indx .EQ. 0), "getIndex(dim, tags): new object")
END BLOCK

! Test 2: an object after Deallocate
BLOCK
  INTEGER(I4B) :: indx(2)

  CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%READ(mshFile=mshFile, error=error)
  CALL mshFile%DEALLOCATE()
  CALL OK(obj%getIndex(dim=1, tag=2) .EQ. 2, &
          "getIndex(dim, tag): after Read")

  CALL obj%DEALLOCATE()
  CALL OK(obj%getIndex(dim=1, tag=2) .EQ. 0, &
          "getIndex(dim, tag): after Deallocate")
  indx = obj%getIndex(dim=2, tag=[4, 5])
  CALL OK(ALL(indx .EQ. 0), "getIndex(dim, tags): after Deallocate")
END BLOCK

END PROGRAM main
