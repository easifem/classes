!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Barh draws horizontal bars

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Barh_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(5), y(5)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

! y holds the bar centers, x the bar lengths
y = [(REAL(ii, DFP), ii=1, 5)]
x = 2.0_DFP * y

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[0.0_DFP, 12.0_DFP], y=[0.0_DFP, 6.0_DFP])

! Test 1: red horizontal bars with black edges
BLOCK
  CALL plt%Barh(y=y, x=x, relWidth=0.6_DFP, fillColor="r", &
                lineColor="k", lineWidth=1.0_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "Barh writes the SVG file")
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
