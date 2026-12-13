!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a time FEDOF to a file unit
!
! Display writes the message first, then the state. For an object that
! is not initiated it writes only the message and isInitiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj
INTEGER(I4B) :: n0
!! number of lines written for an object that is not initiated

CALL e%SetQuietMode(math%yes)

! Test 1: not initiated object writes msg and isInitiated
BLOCK
  INTEGER(I4B) :: unitno
  CHARACTER(256) :: line
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="timefedof:", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "timefedof:") .GT. 0, &
          "not initiated: first line is msg")
  n0 = CountLines(unitno)
  CALL OK(n0 .GE. 2, "not initiated: at least two lines")
  CLOSE (unitno)
END BLOCK

CALL obj%Initiate( &
  order=1, baseContinuity="H1", baseInterpolation="Lagrange", &
  feType=TypeFEVariableOpt%scalar, &
  ipType=TypeQuadratureOpt%equidistance, &
  basisType=TypePolynomialOpt%monomial, &
  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 2: initiated object writes the state and the FE
BLOCK
  INTEGER(I4B) :: unitno, nlines
  CHARACTER(256) :: line
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="timefedof:", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "timefedof:") .GT. 0, &
          "initiated: first line is msg")
  nlines = CountLines(unitno)
  CALL OK(nlines .GT. n0 + 10, "initiated: state and FE written")
  CLOSE (unitno)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Count the lines of a file from its start
FUNCTION CountLines(unitno) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ios
  CHARACTER(256) :: line, iomsg
  REWIND (unitno)
  ans = 0
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans + 1
  END DO readloop
END FUNCTION CountLines

END PROGRAM main
