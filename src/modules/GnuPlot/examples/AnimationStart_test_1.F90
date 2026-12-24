!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing animationStart and animationShow of GnuPlot_
!
! animationStart opens the script. Every following plot adds one frame
! and a `pause <pauseSeconds>` line to the same script.
! animationShow closes the script (and runs it if a command line is
! set).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_animation"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
TYPE(GnuPlot_) :: obj
INTEGER(I4B) :: iframe

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! Test 1: animationStart opens the script
BLOCK
  CALL obj%animationStart(pauseSeconds=0.5_DFP)
  CALL OK(obj%opts%showAnimation, "animationStart: showAnimation")
  CALL OK(ABS(obj%opts%pauseSeconds - 0.5_DFP) .LT. tol, &
          "animationStart: pauseSeconds")
  CALL OK(obj%pltfile%IsOpen(), "animationStart: script open")
END BLOCK

! Test 2: three frames go into the same script
BLOCK
  DO iframe = 1, 3
    CALL obj%plot(x1=x, y1=REAL(iframe, DFP) * x, ls1="w l")
  END DO
  CALL OK(obj%pltfile%IsOpen(), "frames: script still open")
END BLOCK

! Test 3: animationShow closes the script
BLOCK
  CALL obj%animationShow()
  CALL OK(.NOT. obj%opts%showAnimation, "animationShow: showAnimation")
  CALL OK(.NOT. obj%pltfile%IsOpen(), "animationShow: script closed")
  CALL OK(CountLine(fname//".plt", 'plot "-" w l') .EQ. 3, &
          "script: three frames")
  CALL OK(CountText(fname//".plt", "pause ") .EQ. 3, &
          "script: three pauses")
END BLOCK

! Test 4: default pause
BLOCK
  CALL obj%animationStart()
  CALL OK(ABS(obj%opts%pauseSeconds - 2.0_DFP) .LT. tol, &
          "animationStart: default pauseSeconds")
  CALL obj%animationShow()
END BLOCK

CONTAINS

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

END PROGRAM main
