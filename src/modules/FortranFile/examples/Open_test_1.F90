!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Open and close a FortranFile_, write and read a line
!
! The tests check that:
!
! - Open opens the file and gives a unit number,
! - a line written to that unit is in the file after Close,
! - Close closes the file and keeps it on disk,
! - a file initiated with status OLD reads the same line,
! - Open with a given unit number uses that unit.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Open_test_1.txt"
INTEGER(I4B), PARAMETER :: myUnit = 77
TYPE(FortranFile_) :: afile
CHARACTER(32) :: line
LOGICAL :: isthere

CALL e%SetQuietMode(math%yes)

! Test 1: Open gives a unit; Close keeps the file
BLOCK
  CALL afile%Initiate(filename=filename, status="replace", action="write")
  CALL afile%OPEN()
  CALL OK(afile%IsOpen(), "open: IsOpen")
  CALL OK(afile%GetUnitNo() .NE. -1_I4B, "open: unit number")
  WRITE (afile%GetUnitNo(), "(A)") "hello"
  CALL afile%CLOSE()
  CALL OK(.NOT. afile%IsOpen(), "close: not IsOpen")
  INQUIRE (FILE=filename, EXIST=isthere)
  CALL OK(isthere, "close: file kept")
  CALL afile%DEALLOCATE()
END BLOCK

! Test 2: status OLD reads the line written above
BLOCK
  CALL afile%Initiate(filename=filename, status="old", action="read")
  CALL afile%OPEN()
  READ (afile%GetUnitNo(), "(A)") line
  CALL OK(TRIM(line) .EQ. "hello", "old: read the line")
  CALL afile%DEALLOCATE()
END BLOCK

! Test 3: a given unit number is used
BLOCK
  CALL afile%Initiate(filename=filename, unit=myUnit, status="old", &
                      action="read")
  CALL afile%OPEN()
  CALL OK(afile%GetUnitNo() .EQ. myUnit, "unit: given unit used")
  READ (myUnit, "(A)") line
  CALL OK(TRIM(line) .EQ. "hello", "unit: read the line")
  CALL afile%DEALLOCATE(delete=math%yes)
END BLOCK

END PROGRAM main
