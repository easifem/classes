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
USE Test_Method, ONLY: OK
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
  CHARACTER(1024) :: line
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitno, ios, ii
  LOGICAL(LGT) :: isok

  ans = 0
  ii = 0
  OPEN (newunit=unitno, file=fname//".plt", status="OLD", &
        action="READ", iostat=ios, iomsg=iomsg)
  IF (ios .NE. 0) RETURN
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    ii = ii + 1
    isok = ii .GT. start .AND. TRIM(ADJUSTL(line)) .EQ. TRIM(text)
    IF (isok) THEN
      ans = ii
      EXIT readLines
    END IF
  END DO readLines
  CLOSE (unitno)
END FUNCTION FindLine

END PROGRAM main
