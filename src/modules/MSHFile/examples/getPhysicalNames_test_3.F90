!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Get the names of physical groups for an unknown dimension
!
! getPhysicalNames returns an empty array if `dim` is not in 0 to 3.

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

! Test 1: dim above and below the valid range
BLOCK
  TYPE(String), ALLOCATABLE :: names(:)

  names = obj%getPhysicalNames(dim=4)
  CALL OK(ALLOCATED(names), "getPhysicalNames(dim=4): allocated")
  CALL OK(SIZE(names) .EQ. 0, "getPhysicalNames(dim=4): empty")

  names = obj%getPhysicalNames(dim=-1)
  CALL OK(ALLOCATED(names), "getPhysicalNames(dim=-1): allocated")
  CALL OK(SIZE(names) .EQ. 0, "getPhysicalNames(dim=-1): empty")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
