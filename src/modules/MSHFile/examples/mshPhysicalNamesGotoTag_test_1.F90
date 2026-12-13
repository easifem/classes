!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Move the file position to the $PhysicalNames line
!
! GotoTag reads the file until it finds the line $PhysicalNames. The
! next line of the file is the number of physical groups. If the file
! has no such line, GotoTag returns error = -2.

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

! Test 1: the tag is found and the next line is the group count
BLOCK
  INTEGER(I4B) :: tp, unitNo

  CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%GotoTag(mshFile=mshFile, error=error)

  CALL OK(error .EQ. 0, "GotoTag: error is zero")

  unitNo = mshFile%getUnitNo()
  READ (unitNo, *) tp
  CALL OK(tp .EQ. 6, "GotoTag: next line is the group count")
  CALL mshFile%DEALLOCATE()
END BLOCK

! Test 2: a file without the tag gives error = -2
BLOCK
  CALL mshFile%Initiate(filename="./meshdata/no_physical_names.msh", &
                        status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL obj%GotoTag(mshFile=mshFile, error=error)
  CALL OK(error .EQ. -2, "GotoTag (no tag): error is -2")
  CALL mshFile%DEALLOCATE()
END BLOCK

END PROGRAM main
