!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the tags of the physical groups
!
! getPhysicalTags without `dim` returns the tags of all groups, in
! file order. With `dim`, it returns the tags of the groups of that
! dimension only.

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

! Test 1: tags of all groups
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)
  tags = obj%getPhysicalTags()
  CALL OK(ALL(tags .EQ. [1, 2, 3, 4, 5, 6]), "getPhysicalTags: all")
END BLOCK

! Test 2: tags of the groups of one dimension
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tags(:)

  tags = obj%getPhysicalTags(dim=0)
  CALL OK(SIZE(tags) .EQ. 1 .AND. tags(1) .EQ. 1, &
          "getPhysicalTags(dim=0)")

  tags = obj%getPhysicalTags(dim=1)
  CALL OK(SIZE(tags) .EQ. 2, "getPhysicalTags(dim=1): size")
  CALL OK(ALL(tags .EQ. [2, 3]), "getPhysicalTags(dim=1)")

  tags = obj%getPhysicalTags(dim=2)
  CALL OK(ALL(tags .EQ. [4, 5]), "getPhysicalTags(dim=2)")

  tags = obj%getPhysicalTags(dim=3)
  CALL OK(SIZE(tags) .EQ. 1 .AND. tags(1) .EQ. 6, &
          "getPhysicalTags(dim=3)")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
