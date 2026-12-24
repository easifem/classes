!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing the colour palettes of GnuPlot_
!
! The tests call surf with paletteName and read the palette from the
! script, so they test how surf writes it too. They check the first
! and the last colour of palettes with 8, 9 and 17 colours, and that no
! colour appears twice.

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

! Test 3: 17 colours
BLOCK
  CALL CheckPalette("vik", '0 "#020A27",\', '15 "#49201C",\', &
                    '16 "#270408" )')
  CALL OK(CountLine(fname//".plt", '8 "#F7F5F4",\') .EQ. 1, &
          "vik: neutral middle")
  CALL CheckPalette("lapaz", '0 "#1F0B57",\', '15 "#FAE3D3",\', &
                    '16 "#FFF1F0" )')
  CALL CheckPalette("batlow", '0 "#011959",\', '15 "#FCBFD6",\', &
                    '16 "#FACCFA" )')
  CALL CheckPalette("roma", '0 "#7E1700",\', '15 "#194FA5",\', &
                    '16 "#033198" )')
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
