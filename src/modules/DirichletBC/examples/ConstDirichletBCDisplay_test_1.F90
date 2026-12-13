!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Display a list of constant Dirichlet conditions
!
! ConstDirichletBCDisplay has two versions: one for an array of
! ConstDirichletBC_ and one for an array of ConstDirichletBCPointer_.
! The output goes to a file, which the test reads back. The conditions
! are not initiated, so each one prints its label and `isInit: F`.
!
! The tests check that:
!
! - the array version prints a label for each entry,
! - the pointer version prints a label for each entry, and displays only
!   the entries whose pointer is associated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ConstDirichletBC_Class, ONLY: ConstDirichletBC_
USE ConstDirichletBC_Class, ONLY: ConstDirichletBCDisplay
USE ConstDirichletBC_Class, ONLY: ConstDirichletBCPointer_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "ConstDirichletBCDisplay_test_1.txt"
TYPE(ConstDirichletBC_), TARGET :: bcvec(2)
TYPE(ConstDirichletBCPointer_) :: ptrvec(2)
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! Test 1: array of ConstDirichletBC_
BLOCK
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL ConstDirichletBCDisplay(obj=bcvec, msg="bc", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "bc(1)") .GE. 1 .AND. &
          CountLines(outFile, "bc(2)") .GE. 1, "array: one label per entry")
  CALL OK(CountLines(outFile, "isInit") .EQ. 2, &
          "array: every entry displayed")
END BLOCK

! Test 2: array of ConstDirichletBCPointer_, second one not associated
BLOCK
  ptrvec(1)%ptr => bcvec(1)
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL ConstDirichletBCDisplay(obj=ptrvec, msg="ptr", unitNo=unitNo)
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
