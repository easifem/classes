!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set, reset and display the domain of an orthopol space
!
! AbstractOrthopolSpace1D_ stores the domain of the polynomials. The
! default domain is [-1, 1].
!
! - SetParam sets the domain when the argument is present.
! - AbstractOrthopolSpace1DDeallocate resets the domain to [-1, 1].
! - AbstractOrthopolSpace1DDisplay writes the domain.
!
! The domain is private and has no getter, so the test compares the
! text written by AbstractOrthopolSpace1DDisplay.
!
! AbstractOrthopolSpace1D_ is abstract, so the test uses the child
! JacobiSpace1D_.

PROGRAM main
USE AbstractOrthopolSpace1D_Class, ONLY: AbstractOrthopolSpace1D_
USE AbstractOrthopolSpace1D_Class, ONLY: &
  AbstractOrthopolSpace1DDeallocate
USE AbstractOrthopolSpace1D_Class, ONLY: AbstractOrthopolSpace1DDisplay
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj, ref, other
CHARACTER(:), ALLOCATABLE :: textRef, textOther

CALL e%SetQuietMode(math%yes)

! default domain [-1, 1]
textRef = DomainText(ref)

! domain [0, 2] set directly
CALL other%SetParam(domain=[0.0_DFP, 2.0_DFP])
textOther = DomainText(other)

! Test 1: Display writes something
CALL OK(LEN_TRIM(textRef) .GT. 0, "Display writes the domain")

! Test 2: SetParam changes the domain
BLOCK
  CALL obj%SetParam(domain=[0.0_DFP, 2.0_DFP])
  CALL OK(DomainText(obj) .EQ. textOther, "SetParam sets domain [0, 2]")
  CALL OK(DomainText(obj) .NE. textRef, "domain is not [-1, 1]")
END BLOCK

! Test 3: SetParam without domain keeps the domain
BLOCK
  CALL obj%SetParam()
  CALL OK(DomainText(obj) .EQ. textOther, &
          "SetParam without domain keeps [0, 2]")
END BLOCK

! Test 4: AbstractOrthopolSpace1DDeallocate resets the domain
BLOCK
  CALL AbstractOrthopolSpace1DDeallocate(obj)
  CALL OK(DomainText(obj) .EQ. textRef, "domain is reset to [-1, 1]")
END BLOCK

CONTAINS

! Text written by AbstractOrthopolSpace1DDisplay, lines joined
FUNCTION DomainText(sp) RESULT(ans)
  CLASS(AbstractOrthopolSpace1D_), INTENT(INOUT) :: sp
  CHARACTER(:), ALLOCATABLE :: ans
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg

  ans = ""
  OPEN (newunit=unitno, file="SetParam_test_1.txt", status="REPLACE", &
        action="READWRITE")
  CALL AbstractOrthopolSpace1DDisplay(sp, msg="", unitno=unitno)
  REWIND (unitno)
  readLoop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    ans = ans//TRIM(line)//"|"
  END DO readLoop
  CLOSE (unitno, status="DELETE")
END FUNCTION DomainText

END PROGRAM main
