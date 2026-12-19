!> author: Shion Shimizu
! date: 2026-12-17
! summary: Testing WriteDataBlock of GnuPlot_ with a block name
!
! With blockName, the routine writes a named data block: the name, one
! row for each point and the line EOD.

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

CHARACTER(*), PARAMETER :: fname = "gp_writedatablock2"
TYPE(GnuPlot_) :: obj
INTEGER(I4B) :: iblock

CALL e%SetQuietMode(math%yes)

CALL obj%SetFilename(fname)
CALL obj%SetCommandLine("")

! Test 1: a named block with two points
BLOCK
  CALL obj%Initiate()
  CALL obj%WriteDataBlock(x=[1.0_DFP, 2.0_DFP], y=[-1.0_DFP, -4.0_DFP], &
                          blockName="$mydata")
  CALL obj%DEALLOCATE()
  iblock = FindLine("$mydata << EOD", 0)
  CALL OK(iblock .GT. 0, "block name")
  CALL OK(FindLine("EOD", iblock) .EQ. iblock + 3, "block end")
  CALL OK(FindLine("e", 0) .EQ. 0, "no end of inline data")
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
