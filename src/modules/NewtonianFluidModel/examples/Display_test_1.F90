!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a Newtonian fluid model
!
! The output of Display goes to a file, which the test reads back.
!
! The tests check that:
!
! - a model that is not initiated prints msg and its status only,
! - an initiated model also prints its name and dynamicViscosity.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
TYPE(NewtonianFluidModel_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

CALL obj%SetName("water")
CALL obj%SetParam(dynamicViscosity=1.0E-3_DFP)

! Test 1: not initiated, msg and status only
BLOCK
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="fluid", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "fluid") .EQ. 1 .AND. &
          CountLines(outFile, "IsInitiated") .EQ. 1, &
          "not initiated: msg and status")
  CALL OK(CountLines(outFile, "dynamicViscosity") .EQ. 0, &
          "not initiated: no data")
END BLOCK

! Test 2: initiated, name and dynamicViscosity are printed
BLOCK
  CALL obj%SetIsInitiated(math%yes)
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="fluid", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "water") .EQ. 1, "initiated: name")
  CALL OK(CountLines(outFile, "dynamicViscosity") .EQ. 1, &
          "initiated: dynamicViscosity")
END BLOCK

CALL obj%DEALLOCATE()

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
