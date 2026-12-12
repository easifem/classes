!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display writes the node header as a markdown table
!
! Display writes the message, a blank line and a table with the
! number of nodes, the number of entity blocks, the minimum and
! maximum node tags, and the sparse flag. The node tags of the
! sparse mesh are 2, 5 and 9, so the flag is true. An empty message
! is not written.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshFormat_Class, ONLY: mshFormat_
USE mshNodes_Class, ONLY: mshNodes_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outfile = "./mshNodes_Display_test_1_out.txt"
TYPE(mshNodes_) :: sparse, dense

CALL e%SetQuietMode(math%yes)

CALL ReadNodes("./meshdata/mshNodes_sparse.msh", sparse)
CALL ReadNodes("./meshdata/mshNodes_dense.msh", dense)

! Test 1: the table of the sparse mesh
BLOCK
  INTEGER(I4B) :: unitNo
  CHARACTER(100) :: lines(9)

  OPEN (NEWUNIT=unitNo, FILE=outfile, STATUS="REPLACE", ACTION="WRITE")
  CALL sparse%Display(msg="sparse nodes", unitNo=unitNo)
  CLOSE (unitNo)

  CALL ReadLines(lines)

  CALL OK(TRIM(lines(1)) .EQ. "sparse nodes", "Display: message")
  CALL OK(LEN_TRIM(lines(2)) .EQ. 0, "Display: blank line")
  CALL OK(TRIM(lines(3)) .EQ. "| Property | Value |", &
          "Display: table head")
  CALL OK(INDEX(lines(5), "Total Nodes") .GT. 0 &
          .AND. INDEX(lines(5), "|    3 |") .GT. 0, &
          "Display: total nodes is 3")
  CALL OK(INDEX(lines(6), "Total Entities") .GT. 0 &
          .AND. INDEX(lines(6), "|    1 |") .GT. 0, &
          "Display: total entities is 1")
  CALL OK(INDEX(lines(7), "Min Node Tag") .GT. 0 &
          .AND. INDEX(lines(7), "|    2 |") .GT. 0, &
          "Display: min node tag is 2")
  CALL OK(INDEX(lines(8), "Max Node Tag") .GT. 0 &
          .AND. INDEX(lines(8), "|    9 |") .GT. 0, &
          "Display: max node tag is 9")
  CALL OK(INDEX(lines(9), "isSparse") .GT. 0 &
          .AND. INDEX(lines(9), "T |") .GT. 0, &
          "Display: isSparse is true")
END BLOCK

! Test 2: an empty message is not written; dense mesh is not sparse
BLOCK
  INTEGER(I4B) :: unitNo
  CHARACTER(100) :: lines(9)

  OPEN (NEWUNIT=unitNo, FILE=outfile, STATUS="REPLACE", ACTION="WRITE")
  CALL dense%Display(msg="", unitNo=unitNo)
  CLOSE (unitNo)

  CALL ReadLines(lines)

  CALL OK(LEN_TRIM(lines(1)) .EQ. 0, "Display (no msg): blank line first")
  CALL OK(TRIM(lines(2)) .EQ. "| Property | Value |", &
          "Display (no msg): table head second")
  CALL OK(INDEX(lines(8), "isSparse") .GT. 0 &
          .AND. INDEX(lines(8), "F |") .GT. 0, &
          "Display (dense): isSparse is false")
END BLOCK

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=outfile, STATUS="OLD", ACTION="READ")
  CLOSE (unitNo, STATUS="DELETE")
END BLOCK

CALL sparse%DEALLOCATE()
CALL dense%DEALLOCATE()

CONTAINS

SUBROUTINE ReadNodes(filename, nodes)
  CHARACTER(*), INTENT(IN) :: filename
  TYPE(mshNodes_), INTENT(INOUT) :: nodes
  TYPE(TxtFile_) :: mshFile
  TYPE(mshFormat_) :: mshFormat
  INTEGER(I4B) :: error

  CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
  CALL mshFile%OPEN()
  CALL mshFormat%READ(mshFile=mshFile, error=error)
  CALL nodes%READ(mshFile=mshFile, mshFormat=mshFormat, error=error)
  CALL mshFile%DEALLOCATE()
END SUBROUTINE ReadNodes

SUBROUTINE ReadLines(lines)
  CHARACTER(*), INTENT(OUT) :: lines(:)
  INTEGER(I4B) :: unitNo, ii, iostat
  CHARACTER(256) :: iomsg

  lines = ""
  OPEN (NEWUNIT=unitNo, FILE=outfile, STATUS="OLD", ACTION="READ")
  readLoop: DO ii = 1, SIZE(lines)
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) lines(ii)
    IF (iostat .NE. 0) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)
END SUBROUTINE ReadLines

END PROGRAM main
