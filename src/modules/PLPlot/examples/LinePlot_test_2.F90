!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: LinePlot with several y series draws lines and a legend

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "LinePlot_test_2.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(21), y(21, 2)
TYPE(String) :: legendTexts(2)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

x = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 20)]
y(:, 1) = SIN(x)
y(:, 2) = COS(x)
legendTexts(1) = "sin"
legendTexts(2) = "cos"

! Test 1: two columns of y give two lines with legend entries
BLOCK
  CALL plt%LinePlot(x=x, y=y, filename=fname, xlabel="x", &
                    ylabel="y", legendTexts=legendTexts, &
                    title="LinePlot", lineWidth=1.0_DFP, &
                    xmin=0.0_DFP, xmax=2.0_DFP, &
                    ymin=-1.5_DFP, ymax=1.5_DFP)
  CALL OK(FileIsWritten(fname), "LinePlot x1y2 writes the SVG file")
END BLOCK

CALL plt%DEALLOCATE()

CONTAINS

SUBROUTINE DeleteFile(name)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER :: unitno, ios
  CHARACTER(256) :: msg
  OPEN (newunit=unitno, file=name, action="READWRITE", iostat=ios, &
        iomsg=msg)
  IF (ios .EQ. 0) CLOSE (unitno, status="DELETE")
END SUBROUTINE DeleteFile

FUNCTION FileIsWritten(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  LOGICAL :: ans
  INTEGER :: nbytes
  INQUIRE (file=name, exist=ans, size=nbytes)
  IF (ans) ans = nbytes .GT. 0
END FUNCTION FileIsWritten

END PROGRAM main
