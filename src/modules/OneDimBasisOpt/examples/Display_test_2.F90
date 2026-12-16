!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Display writes every option on a file unit
!
! The test writes to a scratch file and looks for the options in it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureOrder=4_I4B, dofType=2_I4B, &
                  transformType=3_I4B)

OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
CALL obj%Display(msg="OneDimBasisOpt:", unitno=unitNo)

! Test 1: the options are in the output
BLOCK
  CALL OK(HasLine("isSpectral:", "FALSE"), "isSpectral")
  CALL OK(HasLine("dofType:", "2"), "dofType")
  CALL OK(HasLine("transformType:", "3"), "transformType")
  CALL OK(HasLine("cellOrient:", "1"), "cellOrient")
  CALL OK(HasLine("feType_char:", "SCALAR"), "feType_char")
END BLOCK

CLOSE (unitNo)
CALL obj%DEALLOCATE()

CONTAINS

! True if one line of the file has both strings
FUNCTION HasLine(key, val) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: key, val
  LOGICAL(LGT) :: ans

  CHARACTER(256) :: aline, iomsg
  INTEGER(I4B) :: iostat

  ans = .FALSE.
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    ans = INDEX(aline, key) .GT. 0 .AND. INDEX(aline, val) .GT. 0
    IF (ans) EXIT readLoop
  END DO readLoop
END FUNCTION HasLine

END PROGRAM main
