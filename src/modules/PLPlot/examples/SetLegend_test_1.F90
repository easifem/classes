!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetLegend adds a legend with a line and a marker entry

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SetLegend_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(11)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

x = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 10)]

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])
CALL plt%Plot2D(x=x, y=x**2, lineColor="b", lineType="-")
CALL plt%Plot2D(x=x, y=SQRT(x), lineType="", pointColor="r", &
                pointType="+")
CALL plt%SetTicks()

! Test 1: one row per series; the columns are
! name, textColor, lineStyle, lineColor, pointStyle, pointColor,
! boxColor. An empty entry leaves that part out.
BLOCK
  CHARACTER(8) :: series(2, 7)
  series(1, :) = [CHARACTER(8) :: "x**2", "k", "-", "b", "", "", ""]
  series(2, :) = [CHARACTER(8) :: "sqrt(x)", "k", "", "", "+", "r", ""]
  CALL plt%SetLegend(corner="upper left", series=series, &
                     lineWidths=[2.0_DFP, 1.0_DFP], &
                     pointScales=[1.0_DFP, 1.0_DFP], &
                     pointCounts=[1, 3], ncol=1)
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "SetLegend writes the SVG file")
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
