!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the kind of a physical group from its dimension
!
! WhoAmI returns "PhysicalPoint", "PhysicalCurve", "PhysicalSurface"
! or "PhysicalVolume" for a group of dimension 0, 1, 2 or 3.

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

! Test 1: one group of each dimension
BLOCK
  TYPE(String) :: ans

  ans = obj%WhoAmI(1)
  CALL OK(ans%chars() .EQ. "PhysicalPoint", "WhoAmI: point")
  ans = obj%WhoAmI(3)
  CALL OK(ans%chars() .EQ. "PhysicalCurve", "WhoAmI: curve")
  ans = obj%WhoAmI(5)
  CALL OK(ans%chars() .EQ. "PhysicalSurface", "WhoAmI: surface")
  ans = obj%WhoAmI(6)
  CALL OK(ans%chars() .EQ. "PhysicalVolume", "WhoAmI: volume")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
