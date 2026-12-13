!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing WriteDataBlock of GnuPlot_
!
! WriteDataBlock(x, y) writes one row "x(i) y(i)" for each point and
! ends the inline data set with a line "e". The script file must be
! open (call Initiate first).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_writedatablock"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
CALL obj%SetUseDefaultPreset(.FALSE.)

! Test 1: two points
BLOCK
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  CALL obj%Initiate()
  CALL obj%pltfile%WRITE("# data")
  CALL obj%WriteDataBlock(x=[1.0_DFP, 2.0_DFP], y=[-1.0_DFP, -4.0_DFP])
  CALL obj%DEALLOCATE()

  line = LineAfter(fname//".plt", "# data", 2)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [2.0_DFP, -4.0_DFP]) .LT. tol), "second row")
  line = LineAfter(fname//".plt", "# data", 3)
  CALL OK(TRIM(ADJUSTL(line)) .EQ. "e", "end of data set")
END BLOCK

CONTAINS

!> The line that comes offset lines after the first line equal to text
FUNCTION LineAfter(filepath, text, offset) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B), INTENT(IN) :: offset
  CHARACTER(1024) :: ans
  INTEGER(I4B) :: unitno, ios, irow
  LOGICAL(LGT) :: isok

  ans = ""
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) ans
    IF (ios .NE. 0) EXIT
    isok = TRIM(ADJUSTL(ans)) .EQ. TRIM(ADJUSTL(text))
    IF (isok) EXIT
  END DO
  DO irow = 1, offset
    READ (unitno, "(A)", IOSTAT=ios) ans
  END DO
  CLOSE (unitno)
END FUNCTION LineAfter

END PROGRAM main
