!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing plotFunc1, plotFunc2 and plotFunc3 of GnuPlot_
!
! - plot(yFunc, xMin, xMax, np, lspec) evaluates y = f(x) at np equally
!   spaced points in [xMin, xMax].
! - plot(yFunc, xVec, lspec) evaluates y = f(x) at the points xVec.
! - plot(xFunc, yFunc, argVec1, argVec2, lspec) evaluates
!   x = fx(a, b) and y = fy(a, b) at each pair (a, b).
!
! The functions are scalar user functions. This test always passes lspec
! and np.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plotfunc"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(GnuPlot_) :: obj
TYPE(String) :: lspec
TYPE(UserFunction_) :: square
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr => NULL()

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! f(x) = x**2
CALL square%Initiate(name="square", returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=1)
fptr => SquareX
CALL square%SetScalarFunctionPointer(func=fptr)

lspec = "w l"

! Test 1: plotFunc1, three points in [0, 2]
BLOCK
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  CALL obj%plot(yFunc=square, xMin=0.0_DFP, xMax=2.0_DFP, np=3, &
                lspec=lspec)
  CALL OK(CountLine(fname//".plt", 'plot "-" w l') .EQ. 1, &
          "plotFunc1: plot command")
  line = LineAfter(fname//".plt", 'plot "-" w l', 3)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [2.0_DFP, 4.0_DFP]) .LT. tol), &
          "plotFunc1: last point")
  line = LineAfter(fname//".plt", 'plot "-" w l', 4)
  CALL OK(TRIM(ADJUSTL(line)) .EQ. "e", "plotFunc1: three points")
END BLOCK

! Test 2: plotFunc2 at given points
BLOCK
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  CALL obj%plot(yFunc=square, xVec=[-1.0_DFP, 3.0_DFP], lspec=lspec)
  line = LineAfter(fname//".plt", 'plot "-" w l', 2)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [3.0_DFP, 9.0_DFP]) .LT. tol), &
          "plotFunc2: second point")
END BLOCK

! Test 3: plotFunc3 with x = a + b and y = a * b
BLOCK
  TYPE(UserFunction_), POINTER :: fx, fy, nofunc
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: gptr
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  NULLIFY (nofunc)
  ALLOCATE (fx, fy)
  CALL fx%Initiate(name="sum", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=2)
  gptr => SumAB
  CALL fx%SetScalarFunctionPointer(func=gptr)
  CALL fy%Initiate(name="product", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=2)
  gptr => ProductAB
  CALL fy%SetScalarFunctionPointer(func=gptr)

  CALL obj%plot(xFunc=fx, yFunc=fy, argVec1=[1.0_DFP, 2.0_DFP], &
                argVec2=[3.0_DFP, 4.0_DFP], lspec=lspec)
  line = LineAfter(fname//".plt", 'plot "-" w l', 2)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [6.0_DFP, 8.0_DFP]) .LT. tol), &
          "plotFunc3: x and y functions")

  ! only xFunc (yFunc is a null pointer): y is argVec2
  CALL obj%plot(xFunc=fx, yFunc=nofunc, argVec1=[1.0_DFP, 2.0_DFP], &
                argVec2=[3.0_DFP, 4.0_DFP], lspec=lspec)
  line = LineAfter(fname//".plt", 'plot "-" w l', 2)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [6.0_DFP, 4.0_DFP]) .LT. tol), &
          "plotFunc3: only x function")

  ! no function: argVec1 and argVec2 are x and y; lspec is not used
  CALL obj%plot(xFunc=nofunc, yFunc=nofunc, &
                argVec1=[1.0_DFP, 2.0_DFP], &
                argVec2=[3.0_DFP, 4.0_DFP], lspec=lspec)
  line = LineAfter(fname//".plt", 'plot "-"', 2)
  READ (line, *) row
  CALL OK(ALL(ABS(row - [2.0_DFP, 4.0_DFP]) .LT. tol), &
          "plotFunc3: no function")

  CALL fx%DEALLOCATE()
  CALL fy%DEALLOCATE()
  DEALLOCATE (fx, fy)
END BLOCK

CALL square%DEALLOCATE()

CONTAINS

SUBROUTINE SquareX(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1)**2
END SUBROUTINE SquareX

SUBROUTINE SumAB(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) + args(2)
END SUBROUTINE SumAB

SUBROUTINE ProductAB(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) * args(2)
END SUBROUTINE ProductAB

!> Number of lines of file filepath equal to text (trailing blanks and
! leading blanks are ignored)
FUNCTION CountLine(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  CHARACTER(1024) :: line
  INTEGER(I4B) :: unitno, ios
  LOGICAL(LGT) :: isok

  ans = 0
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    isok = TRIM(ADJUSTL(line)) .EQ. TRIM(ADJUSTL(text))
    IF (isok) ans = ans + 1
  END DO
  CLOSE (unitno)
END FUNCTION CountLine

!> The line that comes offset lines after the first line equal to text
FUNCTION LineAfter(filepath, text, offset) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B), INTENT(IN) :: offset
  CHARACTER(1024) :: ans
  INTEGER(I4B) :: unitno, ios, irow
  LOGICAL(LGT) :: isok

  ans = ""
  OPEN (NEWUNIT=unitno, FILE=filepath, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios)
  IF (ios .NE. 0) RETURN
  DO
    READ (unitno, "(A)", IOSTAT=ios) ans
    IF (ios .NE. 0) EXIT
    isok = TRIM(ADJUSTL(ans)) .EQ. TRIM(ADJUSTL(text))
    IF (isok) EXIT
  END DO
  DO irow = 1, offset
    READ (unitno, "(A)", IOSTAT=ios) ans
  END DO
  CLOSE (unitno)
END FUNCTION LineAfter

END PROGRAM main
