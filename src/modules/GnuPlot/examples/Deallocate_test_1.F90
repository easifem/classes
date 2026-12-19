!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing Deallocate of GnuPlot_ with pauseAfterDraw
!
! Deallocate runs the command line of the user, and does not change it.
! The command here is `touch <file>`, so gnuplot is not needed: the file
! exists when the command ran.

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

CHARACTER(*), PARAMETER :: fname = "gp_pause"
TYPE(GnuPlot_) :: obj
CHARACTER(*), PARAMETER :: marker = "gp_pause_ran.txt"
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: y(3) = [0.0_DFP, 1.0_DFP, 4.0_DFP]

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: pauseAfterDraw with a command of the user
BLOCK
  LOGICAL(LGT) :: isok
  TYPE(TxtFile_) :: afile

  CALL afile%Initiate(filename=marker, status="OLD", action="READ")
  CALL afile%DEALLOCATE(Delete=math%yes)

  CALL obj%SetCommandLine("touch "//marker)
  obj%opts%pauseAfterDraw = .TRUE.
  CALL obj%plot(x1=x, y1=y, ls1="w l")

  CALL OK(CountLine(fname//".plt", "pause mouse keypress") .EQ. 1, &
          "pause lines in the script")
  INQUIRE (FILE=marker, EXIST=isok)
  CALL OK(isok, "command of the user ran")
  CALL OK(obj%opts%commandline%chars() .EQ. "touch "//marker, &
          "command line kept")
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
