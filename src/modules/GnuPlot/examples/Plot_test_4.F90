!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing plot1 of GnuPlot_ when the call skips a curve
!
! The tests give curves 1 and 3, then curves 1, 3 and 4. They check that
! the script holds one command and one data set for each given curve,
! also after a plot with four curves.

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

CHARACTER(*), PARAMETER :: fname = "gp_plot4"
TYPE(GnuPlot_) :: obj
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

! Test 1: curves 1 and 3
BLOCK
  CALL obj%plot(x1=x, y1=y, ls1="w l", &
                x3=x, y3=2.0_DFP * y, ls3="w p")
  CALL OK(CountLine(fname//".plt", 'plot "-" w l \') .EQ. 1, &
          "curves 1, 3: first command")
  CALL OK(CountLine(fname//".plt", ', "-" w p') .EQ. 1, &
          "curves 1, 3: second command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 2, &
          "curves 1, 3: two data sets")
END BLOCK

! Test 2: curves 1, 3 and 4, after a plot with four curves
BLOCK
  CALL obj%plot(x1=x, y1=y, ls1="w l", x2=x, y2=y, ls2="lw 2", &
                x3=x, y3=y, ls3="lw 3", x4=x, y4=y, ls4="lw 4")
  CALL obj%plot(x1=x, y1=y, ls1="w l", &
                x3=x, y3=y, ls3="w p", x4=x, y4=y, ls4="w lp")
  CALL OK(CountLine(fname//".plt", ', "-" w p \') .EQ. 1, &
          "curves 1, 3, 4: second command")
  CALL OK(CountLine(fname//".plt", ', "-" w lp') .EQ. 1, &
          "curves 1, 3, 4: third command")
  CALL OK(CountLine(fname//".plt", "e") .EQ. 3, &
          "curves 1, 3, 4: three data sets")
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

END PROGRAM main
