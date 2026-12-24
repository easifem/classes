!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing line plots in a multiplot of GnuPlot_
!
! Gnuplot does not support inline data ("-") in a multiplot. The tests
! check that plot1, plot2 and plot3 write named data blocks there, each
! one before its plot command, and that a plot after the multiplot uses
! inline data again.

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

CHARACTER(*), PARAMETER :: fname = "gp_multiplot2"
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP) :: xmat(3, 2), ymat(3, 2)
TYPE(GnuPlot_) :: obj
INTEGER(I4B) :: iblock1, iblock2, iplot

CALL e%SetQuietMode(math%yes)

xmat(:, 1) = x
xmat(:, 2) = 2.0_DFP * x
ymat(:, 1) = x
ymat(:, 2) = -x

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")
! The tests check the script without a figure preset
CALL obj%SetPreset("none")

CALL obj%multiplot([1, 3])
! the second curve is not given
CALL obj%plot(x1=x, y1=x, ls1="w l", x3=x, y3=-x, ls3="w p")
CALL obj%plot(xv=x, ymat=ymat)
CALL obj%plot(xmat=xmat, ymat=ymat, lspec=String("w l;w p"))

! Test 1: panel 1, plot1
BLOCK
  iblock1 = FindLine("$data1 << EOD", 0)
  iblock2 = FindLine("$data2 << EOD", iblock1)
  iplot = FindLine("plot $data1 w l \", iblock2)
  CALL OK(iblock1 .GT. 0, "plot1: first block")
  ! name, three rows and EOD
  CALL OK(iblock2 .EQ. iblock1 + 5, "plot1: second block")
  CALL OK(FindLine("EOD", iblock1) .EQ. iblock1 + 4, "plot1: block end")
  CALL OK(iplot .EQ. iblock2 + 5, "plot1: command after the blocks")
  CALL OK(FindLine(", $data2 w p", iplot) .EQ. iplot + 1, &
          "plot1: second curve")
END BLOCK

! Test 2: panel 2, plot2
BLOCK
  iblock1 = FindLine("$data1 << EOD", iplot)
  iblock2 = FindLine("$data2 << EOD", iblock1)
  iplot = FindLine("plot $data1 notitle \", iblock2)
  CALL OK(iblock1 .GT. 0, "plot2: first block")
  CALL OK(iblock2 .EQ. iblock1 + 5, "plot2: second block")
  CALL OK(iplot .EQ. iblock2 + 5, "plot2: command after the blocks")
  CALL OK(FindLine(", $data2 notitle", iplot) .EQ. iplot + 1, &
          "plot2: second curve")
END BLOCK

! Test 3: panel 3, plot3
BLOCK
  iblock1 = FindLine("$data1 << EOD", iplot)
  iblock2 = FindLine("$data2 << EOD", iblock1)
  iplot = FindLine("plot $data1 w l \", iblock2)
  CALL OK(iblock1 .GT. 0, "plot3: first block")
  CALL OK(iblock2 .EQ. iblock1 + 5, "plot3: second block")
  CALL OK(iplot .EQ. iblock2 + 5, "plot3: command after the blocks")
  CALL OK(FindLine(", $data2 w p", iplot) .EQ. iplot + 1, &
          "plot3: second curve")
END BLOCK

! Test 4: the script has no inline data
BLOCK
  CALL OK(FindLine("unset multiplot", iplot) .GT. 0, "end of multiplot")
  CALL OK(FindLine("e", 0) .EQ. 0, "no inline data")
END BLOCK

! Test 5: a plot after the multiplot
BLOCK
  CALL obj%plot(x1=x, y1=x, ls1="w l")
  iplot = FindLine('plot "-" w l', 0)
  CALL OK(iplot .GT. 0, "after multiplot: inline data")
  CALL OK(FindLine("e", iplot) .EQ. iplot + 4, &
          "after multiplot: end of the data")
  CALL OK(FindLine("$data1 << EOD", 0) .EQ. 0, &
          "after multiplot: no data block")
END BLOCK

CONTAINS

!> Number of the first line equal to text after line start; 0 if none.
! Leading and trailing blanks are ignored.
FUNCTION FindLine(text, start) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B), INTENT(IN) :: start
  INTEGER(I4B) :: ans
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  ans = 0
  CALL ReadAll(fname//".plt", lines)
  lineLoop: DO ii = start + 1, SIZE(lines)
    IF (TRIM(ADJUSTL(lines(ii)%chars())) .EQ. TRIM(text)) THEN
      ans = ii
      EXIT lineLoop
    END IF
  END DO lineLoop
END FUNCTION FindLine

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
