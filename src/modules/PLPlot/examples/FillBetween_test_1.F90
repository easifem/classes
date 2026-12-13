!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FillBetween fills the area between two curves y1 and y0

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "FillBetween_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(21)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

x = [(REAL(ii, DFP) / 10.0_DFP, ii=0, 20)]

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[0.0_DFP, 2.0_DFP], y=[-1.0_DFP, 5.0_DFP])

! Test 1: fill down to zero, then between two curves
BLOCK
  CALL plt%FillBetween(x=x, y1=x, fillColor="b")
  CALL plt%FillBetween(x=x, y1=x**2 + 1.0_DFP, y0=x + 1.0_DFP, &
                       fillColor="r", fillPattern="#", &
                       lineWidth=1.0_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "FillBetween writes the SVG file")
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
