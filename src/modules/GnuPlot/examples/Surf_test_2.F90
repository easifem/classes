!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing surf of GnuPlot_ with one matrix
!
! surf(x) without y and z plots the values x(i, j) over the index grid
! (i, j). The test checks the data block and that the splot command
! takes the height from the third column.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_surf2"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: heights in x
BLOCK
  REAL(DFP) :: zmat(2, 2), row(3)
  CHARACTER(1024) :: line

  zmat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 5.0_DFP], [2, 2])
  CALL obj%surf(x=zmat)
  CALL OK(CountLine(fname//".plt", "splot $xyz u 1:2:3") .EQ. 1, &
          "one matrix: splot command")
  ! rows: (1,1), (2,1), blank, (1,2), (2,2)
  line = LineAfter(fname//".plt", "$xyz << EOD", 5)
  row = ParseRow(line, SIZE(row))
  CALL OK(ALL(ABS(row - [2.0_DFP, 2.0_DFP, 5.0_DFP]) .LT. tol), &
          "one matrix: last point")
END BLOCK

CONTAINS

!> Number of lines of file filepath equal to text (trailing blanks and
! leading blanks are ignored)
FUNCTION CountLine(filepath, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filepath
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  ans = 0
  CALL ReadAll(filepath, lines)
  DO ii = 1, SIZE(lines)
    isok = TRIM(ADJUSTL(lines(ii)%chars())) .EQ. TRIM(ADJUSTL(text))
    IF (isok) ans = ans + 1
  END DO
END FUNCTION CountLine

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
