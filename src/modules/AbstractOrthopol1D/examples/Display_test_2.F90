!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display of an orthopol space writes the message and the domain
!
! Display writes msg first and then the domain. It does not change the
! space, so it also works for an INTENT(IN) object, see SpaceText below.
!
! AbstractOrthopolSpace1D_ is abstract, so the test uses the children
! LegendreSpace1D_, which inherits Display, and JacobiSpace1D_, which
! overrides it.

PROGRAM main
USE AbstractOrthopolSpace1D_Class, ONLY: AbstractOrthopolSpace1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Display of the parent type
BLOCK
  TYPE(LegendreSpace1D_) :: obj
  CHARACTER(:), ALLOCATABLE :: txt

  obj = LegendreSpace1D()
  txt = SpaceText(obj)
  CALL OK(INDEX(txt, "my space") .GT. 0, "message is shown")
  CALL OK(INDEX(txt, "domain=") .GT. INDEX(txt, "my space"), &
          "domain comes after the message")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a child that overrides Display shows the message once
BLOCK
  TYPE(JacobiSpace1D_) :: obj
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: first

  obj = JacobiSpace1D(alpha=1.0_DFP, beta=2.0_DFP)
  txt = SpaceText(obj)
  first = INDEX(txt, "my space")
  CALL OK(first .GT. 0, "child: message is shown")
  CALL OK(INDEX(txt, "my space", BACK=.TRUE.) .EQ. first, &
          "child: message is shown once")
  CALL OK(INDEX(txt, "alpha=") .GT. INDEX(txt, "domain="), &
          "child: alpha comes after the domain")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Returns the output of Display as one line of text
FUNCTION SpaceText(space) RESULT(ans)
  CLASS(AbstractOrthopolSpace1D_), INTENT(IN) :: space
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(512) :: line, iomsg
  INTEGER(I4B) :: unitno, ios

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL space%Display(msg="my space", unitno=unitno)
  REWIND (unitno)
  ans = ""
  readLoop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    ans = ans//TRIM(line)//" "
  END DO readLoop
  CLOSE (unitno)
END FUNCTION SpaceText

END PROGRAM main
