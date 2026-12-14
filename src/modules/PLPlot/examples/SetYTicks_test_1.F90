!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetYTicks draws only the y axis ticks and labels

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SetYTicks_test_1.svg"
TYPE(PLPlot_) :: plt

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP])
CALL plt%Plot2D(x=[0.0_DFP, 1.0_DFP], y=[1.0_DFP, 0.0_DFP])

! Test 1: y ticks every 0.5 on both axes, then x ticks.
! isPrimary is left out: see the notes on yticks in EasyPlplot.
BLOCK
  CALL plt%SetYTicks(d=0.5_DFP, isLogScale=.FALSE., &
                     isSecondary=.TRUE., color="g", lineWidth=1.0_DFP)
  CALL plt%SetXTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "SetYTicks writes the SVG file")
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
