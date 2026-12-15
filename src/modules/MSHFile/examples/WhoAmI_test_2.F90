!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Get the kind of a physical group with an unknown dimension
!
! WhoAmI returns an empty string for a group whose dimension is not in
! 0 to 3. The second group of the mesh file has dimension 4.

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

CALL mshFile%Initiate(filename="./meshdata/physical_names_bad_dim.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: a known and an unknown dimension
BLOCK
  TYPE(String) :: ans

  ans = obj%WhoAmI(1)
  CALL OK(ans%chars() .EQ. "PhysicalSurface", "WhoAmI: surface")
  ans = obj%WhoAmI(2)
  CALL OK(ans%is_allocated(), "WhoAmI (dimension 4): result is set")
  CALL OK(ans%chars() .EQ. "", "WhoAmI (dimension 4): empty string")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
