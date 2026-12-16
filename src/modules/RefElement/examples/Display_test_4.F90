!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Display of an element without a basis writes to the given unit

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RefLine_Class, ONLY: RefLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefLine_) :: obj
REAL(DFP) :: xij(1, 2)

CALL e%SetQuietMode(math%yes)

! An element initiated from xij has no basis
xij(1, :) = [-1.0_DFP, 1.0_DFP]
CALL obj%Initiate(nsd=1, xij=xij)

! Test 1: the NOT ALLOCATED lines are in the file
BLOCK
  INTEGER(I4B) :: unitno

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="RefLine object", unitno=unitno)

  REWIND (unitno)
  CALL OK(HasLine(unitno, "RefLine object"), "message is written")
  REWIND (unitno)
  CALL OK(HasLine(unitno, "baseContinuity: NOT ALLOCATED"), &
          "baseContinuity is NOT ALLOCATED in the file")
  REWIND (unitno)
  CALL OK(HasLine(unitno, "baseInterpolation: NOT ALLOCATED"), &
          "baseInterpolation is NOT ALLOCATED in the file")
  CLOSE (unitno)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if a line of the file contains text
FUNCTION HasLine(unitno, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  !! unit number of the file
  CHARACTER(*), INTENT(IN) :: text
  !! text to look for
  LOGICAL(LGT) :: ans
  !! result of the search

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
