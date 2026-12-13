!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Quiver draws a vector field on a grid

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Quiver_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(10), y(10), u(10, 10), v(10, 10)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

! a rotating field; the grid avoids the origin, where it is zero
x = [(-0.9_DFP + 0.2_DFP * REAL(ii, DFP), ii=0, 9)]
y = x
DO jj = 1, SIZE(y)
  DO ii = 1, SIZE(x)
    u(ii, jj) = -y(jj)
    v(ii, jj) = x(ii)
  END DO
END DO

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1, aspect=1.0_DFP)
CALL plt%SetXYlim(x=[-1.0_DFP, 1.0_DFP], y=[-1.0_DFP, 1.0_DFP])

! Test 1: arrows colored by their length
BLOCK
  CALL plt%Quiver(x=x, y=y, u=u, v=v, c=SQRT(u**2 + v**2), &
                  scaling=1.0_DFP, lineType="-", lineWidth=1.0_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "Quiver writes the SVG file")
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
