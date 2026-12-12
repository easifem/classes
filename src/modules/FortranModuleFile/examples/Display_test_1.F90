!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a FortranModuleFile_ with Display
!
! The test sets the module name, writes the object to a text file with
! Display, and reads the file back. No module file is parsed, so
! userTypes and procs are not allocated.
!
! The tests check that:
!
! - the message, the module name and the moduleDir label are printed,
! - the allocation status of userTypes and procs is printed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

obj%moduleName = "Foo_Class"
obj%moduleDir = "Foo"

OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
CALL obj%Display(msg="my module", unitNo=unitNo)
CLOSE (unitNo)

! Test 1: message and names
BLOCK
  CALL OK(CountLines(outFile, "my module") .GE. 1, "message is printed")
  CALL OK(CountLines(outFile, "Foo_Class") .GE. 1, &
          "module name is printed")
  CALL OK(CountLines(outFile, "moduleDir") .GE. 1, &
          "moduleDir label is printed")
END BLOCK

! Test 2: allocation status of the lists
BLOCK
  CALL OK(CountLines(outFile, "userTypes ALLOCATED") .EQ. 1, &
          "userTypes status is printed")
  CALL OK(CountLines(outFile, "procs ALLOCATED") .EQ. 1, &
          "procs status is printed")
END BLOCK

! Remove the output file
OPEN (newunit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CountLines
!----------------------------------------------------------------------------

! Number of lines of the file that contain substr
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=filename, status="old", action="read")
  readLines: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO readLines
  CLOSE (iunit)
END FUNCTION CountLines

END PROGRAM main
