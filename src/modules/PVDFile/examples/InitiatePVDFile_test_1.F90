!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a PVDFile
!
! InitiatePVDFile creates the file, opens it, and writes the XML
! header, the VTKFile root tag of type Collection and the start tag
! of Collection. Close writes the end tags. The default mode is NEW.
! This test reads the file back and looks for these lines.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PVDFile_Class, ONLY: PVDFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./InitiatePVDFile_test_1.pvd"
TYPE(PVDFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiatePVDFile(filename=filename)

! Test 1: the file is initiated and open after InitiatePVDFile
BLOCK
  CALL OK(obj%isInitiated, "InitiatePVDFile: isInitiated")
  CALL OK(obj%IsOpen(), "InitiatePVDFile: file is open")
  CALL OK(obj%IsWrite(), "InitiatePVDFile: default mode can write")
END BLOCK

CALL obj%CLOSE()

! Test 2: header, root tag and Collection tag, in this order
BLOCK
  INTEGER(I4B) :: n1, n2, n3

  n1 = FindLine(filename, '<?xml version="1.0" encoding="UTF-8"?>')
  n2 = FindLine(filename, '<VTKFile type="Collection"')
  n3 = FindLine(filename, '<Collection>')
  CALL OK(n1 .EQ. 1, "InitiatePVDFile: XML header is line 1")
  CALL OK(n2 .GT. n1, "InitiatePVDFile: VTKFile root tag")
  CALL OK(n3 .GT. n2, "InitiatePVDFile: Collection tag")
END BLOCK

! Test 3: Close writes the end tags in the right order
BLOCK
  INTEGER(I4B) :: n1, n2

  n1 = FindLine(filename, '</Collection>')
  n2 = FindLine(filename, '</VTKFile>')
  CALL OK(n1 .GT. 0, "InitiatePVDFile: </Collection> written")
  CALL OK(n2 .GT. n1, "InitiatePVDFile: </VTKFile> is last")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, lineNo

  ans = 0
  lineNo = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    lineNo = lineNo + 1
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = lineNo
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

END PROGRAM main
