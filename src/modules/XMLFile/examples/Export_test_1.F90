!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export the tag tree of an XMLFile to a new file
!
! Export writes the XML declaration and then the tree under root to a
! new file. Each level is indented by two spaces. The content of an
! element goes on its own line, indented two more spaces. Attribute
! values are written in double quotes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj
CHARACTER(*), PARAMETER :: outFile = "./Export_test_1_out.xml"

CALL e%SetQuietMode(math%yes)

CALL obj%IMPORT(filename="./XMLFile_data_1.xml")
CALL obj%Export(filename=outFile)

! Test 1: the exported file has the expected lines
BLOCK
  CHARACTER(64) :: expected(12), line
  CHARACTER(256) :: msg
  INTEGER(I4B) :: unitNo, ii, ierr, nlines
  LOGICAL(LGT) :: isok

  expected(1) = '<?xml version="1.0" encoding="UTF-8"?>'
  expected(2) = '<VTKFile type="UnstructuredGrid" version="0.1">'
  expected(3) = '  <Piece NumberOfPoints="4" NumberOfCells="1">'
  expected(4) = '    <Points>'
  expected(5) = '      1.0 2.0'
  expected(6) = '    </Points>'
  expected(7) = '    <Cells/>'
  expected(8) = '  </Piece>'
  expected(9) = '  <FieldData>'
  expected(10) = '    hello'
  expected(11) = '  </FieldData>'
  expected(12) = '</VTKFile>'

  OPEN (NEWUNIT=unitNo, FILE=outFile, STATUS="OLD", ACTION="READ")
  isok = .TRUE.
  nlines = 0
  readLoop: DO ii = 1, SIZE(expected) + 1
    READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) line
    IF (ierr .NE. 0) EXIT readLoop
    nlines = nlines + 1
    IF (nlines .GT. SIZE(expected)) EXIT readLoop
    IF (line .NE. expected(ii)) isok = .FALSE.
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(nlines .EQ. SIZE(expected), "Export: number of lines")
  CALL OK(isok, "Export: content of the lines")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
