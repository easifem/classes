!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing AddPlot of GnuPlot_
!
! AddPlot adds one x-y curve at a time. Each curve is written to its
! own CSV file `<dir>/<dataFileName><N>.csv`, where dir is the
! directory of the script file and N counts the curves. With
! append=.TRUE. (default) the plot command continues on the next
! call. The call with append=.FALSE. ends the command and closes the
! script file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_addplot"
CHARACTER(*), PARAMETER :: dname = "gp_addplot_data"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [1.0_DFP, 2.0_DFP, 5.0_DFP]
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! Test 1: first curve keeps the script open
BLOCK
  CALL obj%AddPlot(x=x, y=y, ls="w l", dataFileName=dname)
  CALL OK(obj%addPlotCount .EQ. 1, "first curve: addPlotCount")
  CALL OK(obj%pltfile%IsOpen(), "first curve: script stays open")
END BLOCK

! Test 2: last curve closes the script
BLOCK
  CALL obj%AddPlot(x=x, y=2.0_DFP * y, ls="w p", append=.FALSE., &
                   dataFileName=dname)
  CALL OK(obj%addPlotCount .EQ. 0, "last curve: addPlotCount reset")
  CALL OK(.NOT. obj%pltfile%IsOpen(), "last curve: script closed")
END BLOCK

! Test 3: content of the script
BLOCK
  CALL OK(CountLine(fname//".plt", 'set datafile separator ","') &
          .EQ. 1, "script: CSV separator")
  CALL OK(CountLine(fname//".plt", &
                    'plot "./'//dname//'1.csv" w l \') .EQ. 1, &
          "script: first command")
  CALL OK(CountLine(fname//".plt", &
                    ', "./'//dname//'2.csv" w p') .EQ. 1, &
          "script: second command")
END BLOCK

! Test 4: content of the data files
BLOCK
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  line = NthLine("./"//dname//"1.csv", 3)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [2.0_DFP, 5.0_DFP]) .LT. tol), &
          "data file 1: last row")
  line = NthLine("./"//dname//"2.csv", 1)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [0.0_DFP, 2.0_DFP]) .LT. tol), &
          "data file 2: first row")
END BLOCK

CONTAINS

!> Number of lines of file filepath equal to text (trailing blanks and
! leading blanks are ignored)
FUNCTION CountLine(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  CHARACTER(1024) :: line
  INTEGER(I4B) :: unitno, ios
  LOGICAL(LGT) :: isok

  ans = 0
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    isok = TRIM(ADJUSTL(line)) .EQ. TRIM(ADJUSTL(text))
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountLine

!> Line number n of file filepath
FUNCTION NthLine(filepath, n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  INTEGER(I4B), INTENT(IN) :: n
  CHARACTER(1024) :: ans
  INTEGER(I4B) :: unitno, ios, irow

  ans = ""
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO irow = 1, n
    READ (unitno, "(A)", IOSTAT=ios) ans
  END DO
  CLOSE (unitno)
END FUNCTION NthLine

END PROGRAM main
