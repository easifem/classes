!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plotData of GnuPlot_
!
! plotData(filename, xdata, ydata) writes the script `<filename>.plt`
! for the picture `<filename>.png`. The tests check:
!
! - the file names and the automatic limits,
! - that the settings of the user are the same after the call,
! - that constant data gives a range that is not empty.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_user"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]
CHARACTER(*), PARAMETER :: dname = "gp_plotdata"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: files and limits
BLOCK
  LOGICAL(LGT) :: isok

  CALL DeleteFile(dname//".plt")
  CALL DeleteFile(dname//".plt.plt")
  CALL obj%SetOptions(String("set key left"))
  CALL obj%SetXLim([-5.0_DFP, 5.0_DFP])
  CALL obj%SetXLabel("time", color="red")
  CALL obj%plotData(filename=dname, xdata=x, ydata=y)

  INQUIRE (FILE=dname//".plt", EXIST=isok)
  CALL OK(isok, "script file")
  INQUIRE (FILE=dname//".plt.plt", EXIST=isok)
  CALL OK(.NOT. isok, "no file with .plt twice")
  CALL OK(CountText(dname//".plt", "set term pngcairo") .EQ. 1, &
          "terminal")
  CALL OK(CountLine(dname//".plt", 'set output "'//dname//'.png"') &
          .EQ. 1, "output file")
  CALL OK(CountLine(dname//".plt", "set key left") .EQ. 1, &
          "option of the user in the script")
  CALL CheckRange("x", -0.2_DFP, 2.2_DFP)
  CALL CheckRange("y", -0.4_DFP, 4.4_DFP)
END BLOCK

! Test 2: the settings of the user are back
BLOCK
  CALL OK(obj%opts%filename%chars() .EQ. fname, "filename kept")
  CALL OK(obj%opts%output%LEN() .EQ. 0, "output kept")
  CALL OK(obj%opts%useDefaultTerm, "terminal kept")
  CALL OK(.NOT. obj%opts%runAfterWrite, "command line kept")
  CALL OK(ALLOCATED(obj%opts%options), "options kept")
  CALL OK(ALL(ABS(obj%opts%xaxis%tick%lims - [-5.0_DFP, 5.0_DFP]) &
              .LT. tol), "x limits kept")
  CALL OK(obj%opts%xaxis%label%text .EQ. "time", "x label kept")
  CALL OK(.NOT. obj%opts%yaxis%tick%isConfigured, "y limits kept")
  CALL OK(.NOT. obj%opts%yaxis%label%isConfigured, "y label kept")
END BLOCK

! Test 3: the size and font of a user terminal stay in use
BLOCK
  CALL obj%SetTerm(termType="svg", termSize=[800, 600])
  CALL obj%SetOutput("user.svg")
  CALL obj%plotData(filename=dname, xdata=x, ydata=y)
  CALL OK(CountText(dname//".plt", "set term pngcairo size 800,600") &
          .EQ. 1, "user terminal: size")
  CALL OK(obj%opts%termType%chars() .EQ. "svg", &
          "user terminal: type kept")
  CALL OK(obj%opts%output%chars() .EQ. "user.svg", &
          "user terminal: output kept")
END BLOCK

! Test 4: constant data
BLOCK
  CALL obj%plotData(filename=dname, xdata=x, &
                    ydata=[5.0_DFP, 5.0_DFP, 5.0_DFP])
  CALL CheckRange("y", 4.5_DFP, 5.5_DFP)
  CALL obj%plotData(filename=dname, xdata=x, &
                    ydata=[0.0_DFP, 0.0_DFP, 0.0_DFP])
  CALL CheckRange("y", -0.1_DFP, 0.1_DFP)
END BLOCK

CONTAINS

!> Deletes a file if it exists
SUBROUTINE DeleteFile(filepath)
  CHARACTER(*), INTENT(IN) :: filepath
  INTEGER(I4B) :: unitno, ios

  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", IOSTAT=ios)
  IF (ios .EQ. 0) CLOSE (unitno, STATUS="DELETE")
END SUBROUTINE DeleteFile

!> Checks the range of an axis in the script
SUBROUTINE CheckRange(axis, low, high)
  CHARACTER(*), INTENT(IN) :: axis
  REAL(DFP), INTENT(IN) :: low, high
  CHARACTER(1024) :: line
  INTEGER(I4B) :: unitno, ios, i1, i2, i3
  REAL(DFP) :: lims(2)

  lims = 0.0_DFP
  OPEN (NEWUNIT=unitno, FILE=dname//".plt", STATUS="OLD", &
        ACTION="READ")
  DO
    READ (unitno, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    IF (INDEX(line, "set "//axis//"range [") .EQ. 0) CYCLE
    i1 = INDEX(line, "[")
    i2 = INDEX(line, ":")
    i3 = INDEX(line, "]")
    READ (line(i1 + 1:i2 - 1), *) lims(1)
    READ (line(i2 + 1:i3 - 1), *) lims(2)
  END DO
  CLOSE (unitno)
  CALL OK(ALL(ABS(lims - [low, high]) .LT. tol), axis//" range")
END SUBROUTINE CheckRange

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

!> Number of lines of file filepath that contain text
FUNCTION CountText(filepath, text) RESULT(ans)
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
    isok = INDEX(line, text) .GT. 0
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountText

END PROGRAM main
