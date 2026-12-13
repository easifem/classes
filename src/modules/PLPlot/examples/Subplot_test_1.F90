!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Subplot draws two panels on one figure

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Subplot_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(11)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

x = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 10)]

CALL plt%Set(device="svg", fileName=fname, figSize=[800, 400])
CALL plt%Figure()

! Test 1: two panels, the second with a fixed aspect ratio
BLOCK
  CALL plt%Subplot(ncol=2, nrow=1, i=1)
  CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])
  CALL plt%Plot2D(x=x, y=x**2)
  CALL plt%SetTicks()

  CALL plt%Subplot(ncol=2, nrow=1, i=2, aspect=1.0_DFP)
  CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])
  CALL plt%Plot2D(x=x, y=SQRT(x))
  CALL plt%SetTicks()

  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "Subplot writes the SVG file")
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
