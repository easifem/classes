!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Contour draws contour lines of grid data

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Contour_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: x(21), y(21), z(21, 21)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

! z(i, j) is the value at (x(i), y(j))
x = [(-1.0_DFP + REAL(ii, DFP) / 10.0_DFP, ii=0, 20)]
y = x
DO jj = 1, SIZE(y)
  DO ii = 1, SIZE(x)
    z(ii, jj) = x(ii)**2 - y(jj)**2
  END DO
END DO

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1, aspect=1.0_DFP)
CALL plt%SetXYlim(x=[-1.0_DFP, 1.0_DFP], y=[-1.0_DFP, 1.0_DFP])

! Test 1: ten black dashed contour lines
BLOCK
  CALL plt%Contour(x=x, y=y, z=z, N=10, lineColor="k", lineType="--", &
                   lineWidth=1.0_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "Contour writes the SVG file")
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
