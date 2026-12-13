!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: The root tag written by WriteRootTag
!
! InitiatePVDFile calls WriteRootTag. It writes the XML declaration,
! the VTKFile start tag of type Collection with the byte order, and
! the Collection start tag. This test reads these lines back. It
! assumes a little-endian machine.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PVDFile_Class, ONLY: PVDFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteRootTag_test_1.pvd"
TYPE(PVDFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiatePVDFile(filename=filename, mode="NEW")
CALL obj%CLOSE()

! Test 1: the XML declaration is the first line
BLOCK
  CALL OK(GetLine(filename, 1) .EQ. &
          '<?xml version="1.0" encoding="UTF-8"?>', &
          "WriteRootTag: XML declaration")
END BLOCK

! Test 2: the VTKFile start tag is the second line
BLOCK
  CALL OK(GetLine(filename, 2) .EQ. &
          '<VTKFile type="Collection" version="1.0" '// &
          'byte_order="LittleEndian">', &
          "WriteRootTag: VTKFile start tag")
END BLOCK

! Test 3: the Collection start tag follows the VTKFile tag
BLOCK
  INTEGER(I4B) :: n
  n = FindLine(filename, '<Collection')
  CALL OK(n .GT. 2, "WriteRootTag: Collection after VTKFile")
  CALL OK(GetLine(filename, n) .EQ. '<Collection>', &
          "WriteRootTag: Collection start tag")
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

! Return line lineNo of a file, without leading blanks.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
  ans = ADJUSTL(ans)
END FUNCTION GetLine

END PROGRAM main
