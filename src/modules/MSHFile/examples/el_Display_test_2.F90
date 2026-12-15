!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display prints element counts and tags with more than 4 digits
!
! The header of the mesh file has 12345 elements with the tags 1 to
! 12345. The file holds only the header of the $Elements section, because
! Display does not need the elements.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshElements_Class, ONLY: Display
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mshname = "./meshdata/mshElements_large.msh"
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: mshFormat
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

error = 0
CALL mshFile%Initiate(filename=mshname, status="OLD", action="READ")
CALL mshFile%OPEN()
CALL mshFormat%READ(mshFile=mshFile, error=error)
CALL obj%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: the rows show the full values
BLOCK
  INTEGER(I4B) :: unitNo, ii, iostat
  CHARACTER(100) :: lines(9)
  CHARACTER(256) :: iomsg

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL Display(obj, "elements", unitNo)
  REWIND (unitNo)

  lines = ""
  readLoop: DO ii = 1, SIZE(lines)
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) lines(ii)
    IF (iostat .NE. 0) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)

  CALL OK(INDEX(lines(5), "Total Elements") .GT. 0 &
          .AND. INDEX(lines(5), "| 12345 |") .GT. 0, &
          "Display: total elements is 12345")
  CALL OK(INDEX(lines(6), "Total Entities") .GT. 0 &
          .AND. INDEX(lines(6), " 1 |") .GT. 0, &
          "Display: total entities is 1")
  CALL OK(INDEX(lines(7), "Min Element Tag") .GT. 0 &
          .AND. INDEX(lines(7), " 1 |") .GT. 0, &
          "Display: min element tag is 1")
  CALL OK(INDEX(lines(8), "Max Element Tag") .GT. 0 &
          .AND. INDEX(lines(8), "| 12345 |") .GT. 0, &
          "Display: max element tag is 12345")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
