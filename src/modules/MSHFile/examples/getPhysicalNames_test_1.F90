!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the names of the physical groups
!
! getPhysicalNames without `dim` returns the names of all groups, in
! file order. With `dim`, it returns the names of the groups of that
! dimension only.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE String_Class, ONLY: String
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

! Test 1: names of all groups
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)
  names = obj%getPhysicalNames()
  CALL OK(SIZE(names) .EQ. 6, "getPhysicalNames: six names")
  CALL OK(names(2)%chars() .EQ. "bottom", "getPhysicalNames: name 2")
  CALL OK(names(4)%chars() .EQ. "domain", "getPhysicalNames: name 4")
END BLOCK

! Test 2: names of the groups of one dimension
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)

  names = obj%getPhysicalNames(dim=0)
  CALL OK(SIZE(names) .EQ. 1, "getPhysicalNames(dim=0): size")
  CALL OK(names(1)%chars() .EQ. "corner", "getPhysicalNames(dim=0)")

  names = obj%getPhysicalNames(dim=1)
  CALL OK(SIZE(names) .EQ. 2, "getPhysicalNames(dim=1): size")
  CALL OK(names(1)%chars() .EQ. "bottom" .AND. &
          names(2)%chars() .EQ. "top", "getPhysicalNames(dim=1)")

  names = obj%getPhysicalNames(dim=2)
  CALL OK(names(2)%chars() .EQ. "inlet face", &
          "getPhysicalNames(dim=2)")

  names = obj%getPhysicalNames(dim=3)
  CALL OK(SIZE(names) .EQ. 1 .AND. names(1)%chars() .EQ. "solid", &
          "getPhysicalNames(dim=3)")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
