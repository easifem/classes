!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Close a PVDFile
!
! Close writes the end tags of Collection and VTKFile, then closes
! the file. A second call does nothing, so the end tags are written
! only once. The object stays initiated after Close.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PVDFile_Class, ONLY: PVDFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Close_test_1.pvd"
TYPE(PVDFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiatePVDFile(filename=filename, mode="NEW")
CALL obj%CLOSE()

! Test 1: the file is closed and the object stays initiated
BLOCK
  CALL OK(.NOT. obj%IsOpen(), "Close: file is closed")
  CALL OK(obj%isInitiated, "Close: object stays initiated")
END BLOCK

! Test 2: the end tags are written, Collection first
BLOCK
  INTEGER(I4B) :: n1, n2

  n1 = FindLine(filename, '</Collection>')
  n2 = FindLine(filename, '</VTKFile>')
  CALL OK(n1 .GT. 0, "Close: </Collection> written")
  CALL OK(n2 .GT. n1, "Close: </VTKFile> after </Collection>")
END BLOCK

! Test 3: a second Close does not write the end tags again
BLOCK
  CALL obj%CLOSE()
  CALL OK(CountLines(filename, '</VTKFile>') .EQ. 1, &
          "Close: second call writes nothing")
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

! Return the number of lines that contain key.
FUNCTION CountLines(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! number of lines
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) ans = ans + 1
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION CountLines

END PROGRAM main
