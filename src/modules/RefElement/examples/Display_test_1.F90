!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RefLine_Class, ONLY: RefLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefLine_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(nsd=1, baseContinuity="H1", &
                  baseInterpolation="LagrangeInterpolation")

! Test 1: Display writes the message and the basis to the given unit
BLOCK
  INTEGER(I4B) :: unitno

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="RefLine object", unitno=unitno)
  REWIND (unitno)

  CALL OK(HasLine(unitno, "RefLine object"), "message is written")
  REWIND (unitno)
  CALL OK(HasLine(unitno, "baseContinuity: H1"), &
          "baseContinuity is written")
  REWIND (unitno)
  CALL OK(HasLine(unitno, "baseInterpolation: LagrangeInterpolation"), &
          "baseInterpolation is written")
  CLOSE (unitno)
END BLOCK

! Test 2: without unitno Display writes to stdout
CALL obj%Display(msg="RefLine on stdout")
CALL OK(.TRUE., "Display on stdout runs")

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if a line of the file contains text
FUNCTION HasLine(unitno, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  CHARACTER(256) :: aline, msg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=msg) aline
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(aline, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT readloop
    END IF
  END DO readloop
END FUNCTION HasLine

END PROGRAM main
