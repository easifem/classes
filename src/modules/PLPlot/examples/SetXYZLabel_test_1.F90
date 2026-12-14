!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetXYZLabel draws the 3D box with axis labels

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SetXYZLabel_test_1.svg"
TYPE(PLPlot_) :: plt

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1, is3D=.TRUE.)
CALL plt%SetXYZlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.0_DFP], &
                   z=[0.0_DFP, 1.0_DFP])

! Test 1: red labels on the three axes
BLOCK
  CALL plt%SetXYZLabel(xLabel="x-axis", yLabel="y-axis", &
                       zLabel="z-axis", color="r")
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "SetXYZLabel writes the SVG file")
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
