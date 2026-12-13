!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot3D draws a helix in 3D axes

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Plot3D_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: t(51)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

t = [(REAL(ii, DFP) / 5.0_DFP, ii=0, 50)]

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1, is3D=.TRUE.)
CALL plt%SetXYZlim(x=[-1.0_DFP, 1.0_DFP], y=[-1.0_DFP, 1.0_DFP], &
                   z=[0.0_DFP, 10.0_DFP])

! Test 1: a helix with a line and points
BLOCK
  CALL plt%Plot3D(x=COS(t), y=SIN(t), z=t, lineColor="b", &
                  lineType="-", lineWidth=1.0_DFP, pointColor="r", &
                  pointType=".", pointSize=1.0_DFP)
  CALL plt%SetXYZLabel(xLabel="x", yLabel="y", zLabel="t")
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "Plot3D writes the SVG file")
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
