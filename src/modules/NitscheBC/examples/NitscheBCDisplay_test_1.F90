!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a list of Nitsche boundary conditions
!
! NitscheBCDisplay has two versions: one for an array of NitscheBC_
! and one for an array of NitscheBCPointer_. The output goes to a
! file, which the test reads back. The conditions are not initiated, so
! each one prints its label and `isInit: F`.
!
! The tests check that:
!
! - the array version prints a label for each entry,
! - the pointer version prints a label for each entry, and displays only
!   the entries whose pointer is associated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE NitscheBC_Class, ONLY: NitscheBC_
USE NitscheBC_Class, ONLY: NitscheBCDisplay
USE NitscheBC_Class, ONLY: NitscheBCPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "NitscheBCDisplay_test_1.txt"
TYPE(NitscheBC_), TARGET :: bcvec(2)
TYPE(NitscheBCPointer_) :: ptrvec(2)
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! Test 1: array of NitscheBC_
BLOCK
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL NitscheBCDisplay(obj=bcvec, msg="bc", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "bc(1)") .GE. 1 .AND. &
          CountLines(outFile, "bc(2)") .GE. 1, "array: one label per entry")
  CALL OK(CountLines(outFile, "isInit") .EQ. 2, &
          "array: every entry displayed")
END BLOCK

! Test 2: array of NitscheBCPointer_, second pointer not associated
BLOCK
  ptrvec(1)%ptr => bcvec(1)
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL NitscheBCDisplay(obj=ptrvec, msg="ptr", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "ptr(1)") .GE. 1 .AND. &
          CountLines(outFile, "ptr(2)") .GE. 1, &
          "pointer: one label per entry")
  CALL OK(CountLines(outFile, "isInit") .EQ. 1, &
          "pointer: only associated entries displayed")
  ptrvec(1)%ptr => NULL()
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
