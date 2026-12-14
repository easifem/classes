!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FillBetweenx fills the area between two curves x1 and x0

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "FillBetweenx_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: y(21)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

y = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 20)]

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[-1.0_DFP, 5.0_DFP], y=[0.0_DFP, 2.0_DFP])

! Test 1: fill left to x = 0, then between two curves
BLOCK
  CALL plt%FillBetweenx(y=y, x1=y, fillColor="g")
  CALL plt%FillBetweenx(y=y, x1=y**2 + 1.0_DFP, x0=y + 1.0_DFP, &
                        fillColor="m", lineWidth=1.0_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "FillBetweenx writes the SVG file")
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
