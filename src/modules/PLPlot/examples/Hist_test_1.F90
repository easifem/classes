!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Hist bins data and draws a histogram

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PLPlot_Class, ONLY: PLPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Hist_test_1.svg"
TYPE(PLPlot_) :: plt
REAL(DFP) :: d(100)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL plt%Initiate()
CALL DeleteFile(fname)

! deterministic data in [0, 1]
d = [(MOD(REAL(ii, DFP) * 0.37_DFP, 1.0_DFP), ii=1, 100)]

CALL plt%Set(device="svg", fileName=fname)
CALL plt%Figure()
CALL plt%Subplot(ncol=1, nrow=1, i=1)
CALL plt%SetXYlim(x=[0.0_DFP, 1.0_DFP], y=[0.0_DFP, 1.2_DFP])

! Test 1: ten bins over [0, 1]
BLOCK
  CALL plt%Hist(d=d, N=10, db=[0.0_DFP, 1.0_DFP], relWidth=0.9_DFP, &
                fillColor="g", lineColor="k", lineWidth=1.0_DFP)
  CALL plt%SetTicks()
  CALL plt%Show()
  CALL OK(FileIsWritten(fname), "Hist writes the SVG file")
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
