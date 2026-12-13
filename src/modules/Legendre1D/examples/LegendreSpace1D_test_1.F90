!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a Legendre space with LegendreSpace1D
!
! LegendreSpace1D() returns a LegendreSpace1D_ whose domain is [-1, 1].
! Display prints the domain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the constructed space returns Legendre values
BLOCK
  TYPE(LegendreSpace1D_) :: obj

  obj = LegendreSpace1D()
  CALL OK(ABS(obj%GetNormSqr(n=0_I4B) - 2.0_DFP) .LT. tol, &
          "norm of P0 is 2")
END BLOCK

! Test 2: Display prints the domain [-1, 1]
BLOCK
  TYPE(LegendreSpace1D_) :: obj
  CHARACTER(:), ALLOCATABLE :: txt

  obj = LegendreSpace1D()
  txt = DisplayText(obj)
  CALL OK(INDEX(txt, "domain") .GT. 0, "Display prints the domain")
  CALL OK(INDEX(txt, "-1") .GT. 0, "domain starts at -1")
END BLOCK

CONTAINS

! Returns the output of Display as one line of text
FUNCTION DisplayText(space) RESULT(ans)
  TYPE(LegendreSpace1D_), INTENT(INOUT) :: space
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(512) :: line, iomsg
  INTEGER(I4B) :: unitno, ios

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL space%Display("space", unitno=unitno)
  REWIND (unitno)
  ans = ""
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans//TRIM(line)//" "
  END DO readloop
  CLOSE (unitno)
END FUNCTION DisplayText

END PROGRAM main
