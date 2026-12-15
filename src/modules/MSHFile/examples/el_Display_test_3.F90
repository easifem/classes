!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display the header of an empty $Elements section
!
! Gmsh writes the header "0 0 0 0" for a mesh without elements. The table
! has four rows with zeros. It must not say that the tags are sparse,
! because there are no tags.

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

CHARACTER(*), PARAMETER :: mshname = "./meshdata/mshElements_empty.msh"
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

! Test 1: Read accepts an empty section
CALL OK(error .EQ. 0, "Read (empty): error is zero")
CALL OK(obj%GetNumElements() .EQ. 0, "Read (empty): numElements")

! Test 2: the table has the four zero rows and nothing after them
BLOCK
  INTEGER(I4B) :: unitNo, ii, iostat
  CHARACTER(100) :: lines(10)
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
          .AND. INDEX(lines(5), " 0 |") .GT. 0, &
          "Display (empty): total elements is 0")
  CALL OK(INDEX(lines(8), "Max Element Tag") .GT. 0 &
          .AND. INDEX(lines(8), " 0 |") .GT. 0, &
          "Display (empty): max element tag is 0")
  CALL OK(ALL(INDEX(lines, "isSparse") .EQ. 0), &
          "Display (empty): no row for sparse tags")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
