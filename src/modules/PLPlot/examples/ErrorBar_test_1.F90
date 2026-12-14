!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: ErrorBar draws x and y error bars

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ErrorBar_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(5), y(5), err(5)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

x = [(REAL(ii, DFP), ii=1, 5)]
y = 2.0_DFP * x
err = 0.2_DFP * x

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[0.0_DFP, 6.0_DFP], y=[0.0_DFP, 12.0_DFP])

! Test 1: y error bars, then x and y error bars with a style
BLOCK
  CALL plt%ErrorBar(x=x, y=y, yerr=err)
  CALL plt%ErrorBar(x=x, y=y + 1.0_DFP, xerr=err, yerr=err, &
                    lineColor="r", lineType="-", lineWidth=1.5_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "ErrorBar writes the SVG file")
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
