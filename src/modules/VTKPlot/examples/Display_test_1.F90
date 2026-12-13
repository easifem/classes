!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a VTKPlot_ object
!
! Display writes one line: msg followed by "# PLOT ENGINE : VTK".
! Here the line goes to a file, which the test reads back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKPlot_Class, ONLY: VTKPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_1.txt"
TYPE(VTKPlot_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate()

! Test 1: Display writes msg and the engine name
BLOCK
  INTEGER(I4B) :: unitNo
  CHARACTER(256) :: aline

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(msg="my plot: ", unitno=unitNo)
  CLOSE (unitNo)

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  READ (unitNo, "(A)") aline
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(INDEX(aline, "my plot:") .GT. 0, "Display: msg is written")
  CALL OK(INDEX(aline, "# PLOT ENGINE : VTK") .GT. 0, &
          "Display: engine name is written")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
