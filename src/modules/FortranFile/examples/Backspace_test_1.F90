!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Move one record back in a FortranFile_
!
! A file with three lines is written and closed. It is then opened
! with status OLD and action READ.
!
! The tests check that:
!
! - after reading two lines, Backspace makes the next read give the
!   second line again,
! - FortranFileBackspace does the same as the method,
! - Backspace on a file that is not open does nothing.
!
! At the end the file is opened again and deleted.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE FortranFile_Class, ONLY: FortranFileBackspace
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Backspace_test_1.txt"
TYPE(FortranFile_) :: afile
CHARACTER(32) :: line

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename=filename, status="replace", action="write")
CALL afile%OPEN()
WRITE (afile%GetUnitNo(), "(A)") "one"
WRITE (afile%GetUnitNo(), "(A)") "two"
WRITE (afile%GetUnitNo(), "(A)") "three"
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=filename, status="old", action="read")
CALL afile%OPEN()

! Test 1: Backspace after reading two lines
BLOCK
  READ (afile%GetUnitNo(), "(A)") line
  READ (afile%GetUnitNo(), "(A)") line
  CALL afile%BACKSPACE()
  READ (afile%GetUnitNo(), "(A)") line
  CALL OK(TRIM(line) .EQ. "two", "backspace: second line again")
END BLOCK

! Test 2: the generic FortranFileBackspace
BLOCK
  CALL FortranFileBackspace(afile)
  READ (afile%GetUnitNo(), "(A)") line
  CALL OK(TRIM(line) .EQ. "two", "FortranFileBackspace: second line")
END BLOCK

! Test 3: Backspace on a closed file does nothing
BLOCK
  CALL afile%CLOSE()
  CALL afile%BACKSPACE()
  CALL OK(.NOT. afile%IsOpen(), "closed: still closed")
END BLOCK

! Delete Backspace_test_1.txt. Delete removes only an open file,
! so open it again first.
CALL afile%OPEN()
CALL afile%DEALLOCATE(delete=math%yes)
END PROGRAM main
