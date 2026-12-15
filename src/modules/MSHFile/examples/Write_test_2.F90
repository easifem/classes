!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write an mshPhysicalNames_ object that cannot change
!
! Write does not change the object, so it accepts an INTENT(IN) argument.
! The test checks the lines of the written $PhysicalNames section.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outname = "./Write_test_2_out.msh"
TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: afile
CHARACTER(64) :: aline(9)
INTEGER(I4B) :: error, ii, unitNo

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename="./meshdata/physical_names.msh", &
                    status="OLD", action="READ")
CALL afile%OPEN()
error = 0
CALL obj%READ(mshFile=afile, error=error)
CALL afile%DEALLOCATE()
CALL OK(error .EQ. 0, "Read: no error")

CALL afile%Initiate(filename=outname, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL WriteNames(obj, afile)
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=outname, status="OLD", action="READ")
CALL afile%OPEN()
unitNo = afile%GetUnitNo()
DO ii = 1, SIZE(aline)
  READ (unitNo, "(A)") aline(ii)
END DO
CALL afile%DEALLOCATE(delete=math%yes)

! Test 1: the tags and the number of groups
CALL OK(TRIM(aline(1)) .EQ. "$PhysicalNames", "Write: first line")
CALL OK(TRIM(aline(2)) .EQ. "6", "Write: number of groups")
CALL OK(TRIM(aline(9)) .EQ. "$EndPhysicalNames", "Write: last line")

! Test 2: one line per group
CALL OK(TRIM(aline(3)) .EQ. '0 1 "corner"', "Write: first group")
CALL OK(TRIM(aline(7)) .EQ. '2 5 "inlet face"', "Write: fifth group")
CALL OK(TRIM(aline(8)) .EQ. '3 6 "solid"', "Write: last group")

CALL obj%DEALLOCATE()

CONTAINS

! Writes an object that this routine cannot change
SUBROUTINE WriteNames(names, bfile)
  TYPE(mshPhysicalNames_), INTENT(IN) :: names
  TYPE(TxtFile_), INTENT(INOUT) :: bfile
  CALL names%WRITE(afile=bfile)
END SUBROUTINE WriteNames

END PROGRAM main
