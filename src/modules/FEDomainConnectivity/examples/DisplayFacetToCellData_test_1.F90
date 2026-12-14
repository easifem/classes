!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the facet to cell data
!
! DisplayFacetToCellData(msg, unitno) writes msg and whether the facet to
! cell data is allocated. If it is, it then writes a header line and one
! line per facet. Here the object has no facet data, so it writes two
! lines. The test writes to a scratch file and counts the lines.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(FEDomainConnectivity_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! Test 1: display to the screen
BLOCK
  CALL obj%DisplayFacetToCellData(msg="facet to cell data:")
  CALL OK(math%yes, "display to screen: no crash")
END BLOCK

! Test 2: display to a file; msg and the allocation status are written
BLOCK
  INTEGER :: unitno, ios
  INTEGER(I4B) :: nline
  CHARACTER(256) :: line, iomsg

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%DisplayFacetToCellData(msg="facet to cell data:", &
                                  unitno=unitno)
  REWIND (unitno)

  nline = 0
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    IF (LEN_TRIM(line) .GT. 0) nline = nline + 1
  END DO readloop
  CLOSE (unitno)

  CALL OK(nline .EQ. 2_I4B, "display to file: two lines")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
