!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing contour1, surf and plot3d of GnuPlot_ with y but without z
!
! The call is wrong: y needs z. The tests check that each method raises
! one error, and that it then plots x over the index grid. contour1
! raises the error only in a debug build.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_contour4"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xm(2, 2), ym(2, 2)
INTEGER(I4B) :: nerr
#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
CALL e%SetStopOnError(math%no)

xm = RESHAPE([3.0_DFP, 5.0_DFP, 7.0_DFP, 9.0_DFP], [2, 2])
ym = 1.0_DFP

! Test 1: contour1
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%contour(x=xm, y=ym)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "contour1: errors")
  CALL CheckFirstRow([1.0_DFP, 1.0_DFP, 3.0_DFP], "contour1: index grid")
END BLOCK

! Test 2: surf
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%surf(x=xm, y=ym)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 1, "surf: errors")
  CALL CheckFirstRow([1.0_DFP, 1.0_DFP, 3.0_DFP], "surf: index grid")
END BLOCK

! Test 3: plot3d
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%plot3d(x=[3.0_DFP, 5.0_DFP], y=[1.0_DFP, 1.0_DFP])
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 1, "plot3d: errors")
  CALL CheckFirstRow([1.0_DFP, 3.0_DFP], "plot3d: index grid")
END BLOCK

CONTAINS

!> Checks the first row of the data block
SUBROUTINE CheckFirstRow(expected, label)
  REAL(DFP), INTENT(IN) :: expected(:)
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP) :: row(SIZE(expected))
  CHARACTER(1024) :: line

  line = LineAfter(fname//".plt", "$xyz << EOD", 1)
  row = ParseRow(line, SIZE(row))
  CALL OK(ALL(ABS(row - expected) .LT. tol), label)
END SUBROUTINE CheckFirstRow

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
