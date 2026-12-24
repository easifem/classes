!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plotFunc1 of GnuPlot_ without np
!
! Without np, plot(yFunc, xMin, xMax, lspec) uses 50 points. The test
! checks the number of points and the last point.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_plotfunc2"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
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

! Test 1: the default number of points
BLOCK
  TYPE(String) :: lspec
  REAL(DFP) :: row(2)
  CHARACTER(1024) :: line

  lspec = "w l"
  CALL obj%plot(yFunc=square, xMin=0.0_DFP, xMax=2.0_DFP, lspec=lspec)
  line = LineAfter(fname//".plt", 'plot "-" w l', 50)
  row = ParseRow(line, SIZE(row))
  CALL OK(ALL(ABS(row - [2.0_DFP, 4.0_DFP]) .LT. tol), &
          "no np: point 50 is the last point")
  line = LineAfter(fname//".plt", 'plot "-" w l', 51)
  CALL OK(TRIM(ADJUSTL(line)) .EQ. "e", "no np: 50 points")
END BLOCK

CALL square%DEALLOCATE()

CONTAINS

SUBROUTINE SquareX(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1)**2
END SUBROUTINE SquareX

!> The line that comes offset lines after the first line equal to text
FUNCTION LineAfter(filepath, text, offset) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B), INTENT(IN) :: offset
  CHARACTER(1024) :: ans
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  ans = ""
  CALL ReadAll(filepath, lines)
  lineLoop: DO ii = 1, SIZE(lines)
    isok = TRIM(ADJUSTL(lines(ii)%chars())) .EQ. TRIM(ADJUSTL(text))
    IF (.NOT. isok) CYCLE lineLoop
    IF (ii + offset .LE. SIZE(lines)) ans = lines(ii + offset)%chars()
    EXIT lineLoop
  END DO lineLoop
END FUNCTION LineAfter

!> Lines of the text file filepath
SUBROUTINE ReadAll(filepath, lines)
  CHARACTER(*), INTENT(IN) :: filepath
  TYPE(String), ALLOCATABLE, INTENT(OUT) :: lines(:)
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=filepath, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE()
  IF (.NOT. ALLOCATED(lines)) ALLOCATE (lines(0))
END SUBROUTINE ReadAll

!> The first n numbers of line; the numbers are separated by blanks
FUNCTION ParseRow(line, n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: line
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: ans(n)
  TYPE(String) :: aline
  TYPE(String), ALLOCATABLE :: tokens(:)
  INTEGER(I4B) :: ii, jj

  ans = 0.0_DFP
  aline = TRIM(line)
  CALL aline%split(tokens=tokens, sep=" ")
  jj = 0
  tokenLoop: DO ii = 1, SIZE(tokens)
    IF (tokens(ii)%LEN_TRIM() .EQ. 0) CYCLE tokenLoop
    IF (jj .EQ. n) EXIT tokenLoop
    jj = jj + 1
    ans(jj) = tokens(ii)%to_number(kind=1.0_DFP)
  END DO tokenLoop
END FUNCTION ParseRow

END PROGRAM main
