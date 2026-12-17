!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing the colour palettes of GnuPlot_
!
! GetColorPaletteScript is private, so the tests call surf with
! paletteName and read the palette from the script. They check the first
! and the last colour of palettes with 8, 9 and 10 colours, and that no
! colour appears twice.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GnuPlot_Class, ONLY: GnuPlot_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "gp_palette"
TYPE(GnuPlot_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: 8 colours
BLOCK
  CALL CheckPalette("set1", '0 "#E41A1C",\', '6 "#A65628",\', &
                    '7 "#F781BF" )')
END BLOCK

! Test 2: 9 colours
BLOCK
  CALL CheckPalette("jet", '0 "#000090",\', '7 "#ee0000",\', &
                    '8 "#7f0000" )')
END BLOCK

! Test 3: 10 colours
BLOCK
  CALL CheckPalette("vik", '0 "#001261",\', '8 "#8B2706",\', &
                    '9 "#590008" )')
END BLOCK

CONTAINS

!> Plots a small surface and checks three lines of the palette
SUBROUTINE CheckPalette(name, first, secondLast, last)
  CHARACTER(*), INTENT(IN) :: name
  CHARACTER(*), INTENT(IN) :: first
  CHARACTER(*), INTENT(IN) :: secondLast
  CHARACTER(*), INTENT(IN) :: last
  REAL(DFP) :: x(2, 2), y(2, 2)

  x = RESHAPE([0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
  y = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP], [2, 2])

  CALL obj%surf(x=x, y=y, z=x + y, paletteName=name)
  CALL OK(CountLine(fname//".plt", first) .EQ. 1, name//": first")
  CALL OK(CountLine(fname//".plt", secondLast) .EQ. 1, &
          name//": second last")
  CALL OK(CountLine(fname//".plt", last) .EQ. 1, name//": last")
END SUBROUTINE CheckPalette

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

END PROGRAM main
