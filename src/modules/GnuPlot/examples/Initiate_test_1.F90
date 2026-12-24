!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate, Deallocate and Display of GnuPlot_
!
! Initiate opens the script file `<filename>.plt` and writes its header
! (signature, terminal, style). A new object has the figure preset
! "default": a 9 cm PDF file. The preset "none" gives the old header with
! the terminal wxt and the default style. Deallocate closes the file and
! runs the command line. Here SetCommandLine("") switches off the run,
! so gnuplot is not needed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_initiate"
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: Initiate opens the script file and writes the header
BLOCK
  CALL obj%Initiate()
  CALL OK(obj%isInitiated, "Initiate: isInitiated is true")
  CALL OK(obj%pltfile%IsOpen(), "Initiate: script file is open")
  ! a second call does nothing while the file is open
  CALL obj%Initiate()
  CALL OK(obj%pltfile%IsOpen(), "Initiate: second call keeps the file")
END BLOCK

! Test 2: Deallocate closes the file and resets isInitiated
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated, "Deallocate: isInitiated is false")
  CALL OK(.NOT. obj%pltfile%IsOpen(), "Deallocate: file is closed")
END BLOCK

! Test 3: content of the header, with the preset "default"
BLOCK
  CALL OK(CountText(fname//".plt", "# Gnuplot_Class in EASIFEM") .EQ. 1, &
          "Initiate: signature line")
  CALL OK(CountText(fname//".plt", "set term pdfcairo size 9cm,6.5cm") &
          .EQ. 1, "Initiate: terminal of the preset default")
  CALL OK(CountText(fname//".plt", 'set output "'//fname//'.pdf"') &
          .EQ. 1, "Initiate: output of the preset default")
  CALL OK(CountText(fname//".plt", "# preset default") .EQ. 1, &
          "Initiate: style of the preset default")
END BLOCK

! Test 4: the preset "none" writes the old header
BLOCK
  CALL obj%SetPreset("none")
  CALL obj%Initiate()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set term wxt") .EQ. 1, &
          "none: default terminal")
  CALL OK(CountText(fname//".plt", "set style data linespoints") .EQ. 1, &
          "none: default style")
  CALL OK(CountText(fname//".plt", "# preset") .EQ. 0, &
          "none: no figure preset")
END BLOCK

! Test 5: no preset and a user terminal
BLOCK
  CALL obj%SetUseDefaultPreset(.FALSE.)
  CALL obj%SetTerm(termType="pngcairo", termSize=[800, 600])
  CALL obj%SetOutput(fname//".png")
  CALL obj%Initiate()
  CALL obj%DEALLOCATE()
  CALL OK(CountText(fname//".plt", "set term pngcairo size 800,600") &
          .EQ. 1, "Initiate: user terminal")
  CALL OK(CountText(fname//".plt", 'set output "'//fname//'.png"') &
          .EQ. 1, "Initiate: output line")
  CALL OK(CountText(fname//".plt", "set style data") .EQ. 0, &
          "Initiate: no preset")
END BLOCK

! Test 6: Deallocate does nothing when the object is not initiated
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated, "Deallocate: second call is a no-op")
END BLOCK

! Test 7: Display writes the message and the class name
BLOCK
  INTEGER(I4B) :: unitno
  OPEN (NEWUNIT=unitno, FILE=fname//"_display.txt", STATUS="REPLACE", &
        ACTION="WRITE")
  CALL obj%Display("GnuPlot object", unitno=unitno)
  CLOSE (unitno)
  CALL OK(CountText(fname//"_display.txt", "#GNUPLOT CLASS") .EQ. 1, &
          "Display: class name")
  CALL OK(CountText(fname//"_display.txt", "GnuPlot object") .EQ. 1, &
          "Display: message")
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

END PROGRAM main
