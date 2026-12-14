!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: LinePlot with one y series writes a complete plot file

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "LinePlot_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(21), y(21)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

x = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 20)]
y = SIN(x)

! Test 1: one call sets up the device from the file extension,
! draws the line with points, and closes the file.
BLOCK
  CALL plt%LinePlot(x=x, y=y, filename=fname, lineColor="b", &
                    lineType="-", lineWidth=2.0_DFP, pointColor="r", &
                    pointType="+", pointSize=1.0_DFP, &
                    xlabel="x", ylabel="sin(x)", title="LinePlot")
  CALL OK(FileIsWritten(fname), "LinePlot x1y1 writes the SVG file")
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
