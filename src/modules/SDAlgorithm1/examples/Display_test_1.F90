!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Display of SDAlgorithm1_
!
! Display writes the message, the parameters and the coefficients to a
! unit. The test writes to a scratch file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SDAlgorithm1_Class, ONLY: SDAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SDAlgorithm1_) :: obj
INTEGER(I4B) :: unitno

CALL e%SetQuietMode(math%yes)

CALL obj%AlphaMethod(alpha=1.0_DFP)
CALL obj%Initiate(dt=0.1_DFP)

OPEN (newunit=unitno, status="scratch", action="readwrite")
CALL obj%Display("SDAlgorithm1 test", unitno=unitno)

! Test 1: the first line is the message
BLOCK
  CHARACTER(256) :: line

  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(TRIM(line) .EQ. "SDAlgorithm1 test", "first line is msg")
END BLOCK

! Test 2: the name, alpha and tanmat are displayed
BLOCK
  CALL OK(HasLine(unitno, "name:"), "name is displayed")
  CALL OK(HasLine(unitno, "alpha:"), "alpha is displayed")
  CALL OK(HasLine(unitno, "tanmat:"), "tanmat is displayed")
END BLOCK

CLOSE (unitno)

! Test 3: an INTENT(IN) object can be displayed
BLOCK
  OPEN (newunit=unitno, status="scratch", action="readwrite")
  CALL Show(obj, unitno)
  CALL OK(HasLine(unitno, "tanmat:"), "Display of an INTENT(IN) object")
  CLOSE (unitno)
END BLOCK

CONTAINS

! Displays an object that the routine cannot change
SUBROUTINE Show(algo, iunit)
  TYPE(SDAlgorithm1_), INTENT(IN) :: algo
  INTEGER(I4B), INTENT(IN) :: iunit

  CALL algo%Display("SDAlgorithm1 test", unitno=iunit)
END SUBROUTINE Show

! True if a line of the file starts with key
FUNCTION HasLine(iunit, key) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(*), INTENT(IN) :: key
  LOGICAL(LGT) :: ans

  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  REWIND (iunit)
  lines: DO
    READ (iunit, "(A)", iostat=ios, iomsg=msg) line
    IF (ios .NE. 0) EXIT lines
    IF (INDEX(ADJUSTL(line), key) .EQ. 1) THEN
      ans = .TRUE.
      EXIT lines
    END IF
  END DO lines
END FUNCTION HasLine

END PROGRAM main
