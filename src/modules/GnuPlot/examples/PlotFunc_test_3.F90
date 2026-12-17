!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plotFunc1, plotFunc2 and plotFunc3 without options
!
! The tests check that:
!
! - all three methods plot without lspec,
! - plotFunc3 with only yFunc plots y = fy(a, b) against x = a, both
!   when xFunc is a null pointer and when it is absent.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plotfunc3"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: a(2) = [1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: b(2) = [3.0_DFP, 4.0_DFP]
TYPE(UserFunction_) :: square
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr => NULL()

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! f(x) = x**2
CALL square%Initiate(name="square", returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=1)
fptr => SquareX
CALL square%SetScalarFunctionPointer(func=fptr)

! Test 1: plotFunc1 without lspec
BLOCK
  CALL obj%plot(yFunc=square, xMin=0.0_DFP, xMax=2.0_DFP, np=3)
  CALL CheckRow(3, [2.0_DFP, 4.0_DFP], "plotFunc1: no lspec")
END BLOCK

! Test 2: plotFunc2 without lspec
BLOCK
  CALL obj%plot(yFunc=square, xVec=[-1.0_DFP, 3.0_DFP])
  CALL CheckRow(2, [3.0_DFP, 9.0_DFP], "plotFunc2: no lspec")
END BLOCK

! Test 3: plotFunc3 with y = a * b only
BLOCK
  TYPE(UserFunction_), POINTER :: fy, nofunc
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: gptr

  NULLIFY (nofunc)
  ALLOCATE (fy)
  CALL fy%Initiate(name="product", returnType=fevaropt%scalar, &
                   argType=fevaropt%space, numArgs=2)
  gptr => ProductAB
  CALL fy%SetScalarFunctionPointer(func=gptr)

  CALL obj%plot(xFunc=nofunc, yFunc=fy, argVec1=a, argVec2=b)
  CALL CheckRow(2, [2.0_DFP, 8.0_DFP], "plotFunc3: xFunc is null")

  CALL obj%plot(yFunc=fy, argVec1=a, argVec2=b)
  CALL CheckRow(2, [2.0_DFP, 8.0_DFP], "plotFunc3: xFunc is absent")

  CALL obj%plot(argVec1=a, argVec2=b)
  CALL CheckRow(2, [2.0_DFP, 4.0_DFP], "plotFunc3: no function")

  CALL fy%DEALLOCATE()
  DEALLOCATE (fy)
END BLOCK

CALL square%DEALLOCATE()

CONTAINS

!> Checks data row irow after the plot command
SUBROUTINE CheckRow(irow, expected, label)
  INTEGER(I4B), INTENT(IN) :: irow
  REAL(DFP), INTENT(IN) :: expected(2)
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  line = LineAfter(fname//".plt", 'plot "-"', irow)
  READ (line, *) row
  CALL OK(ALL(ABS(row - expected) .LT. tol), label)
END SUBROUTINE CheckRow

SUBROUTINE SquareX(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1)**2
END SUBROUTINE SquareX

SUBROUTINE ProductAB(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) * args(2)
END SUBROUTINE ProductAB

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
