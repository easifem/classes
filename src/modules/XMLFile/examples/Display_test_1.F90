!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the state of an XMLFile on a unit
!
! Display writes the state of the file (name, flags, version) and the
! root tag. An object that is not initiated writes one line only.
! This test writes to a scratch file and reads the first line back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: an object that is not initiated
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: unitNo, ierr

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display(msg="obj", unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) line
  CLOSE (unitNo)
  CALL OK(ierr .EQ. 0, "Display (not initiated): one line written")
  CALL OK(INDEX(line, "XMLFile is not Initiated") .GT. 0, &
          "Display: not initiated")
END BLOCK

! Test 2: an imported file
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(256) :: line, firstLine, msg
  INTEGER(I4B) :: unitNo, ierr, nlines

  CALL obj%IMPORT(filename="./XMLFile_data_1.xml")
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display(msg="obj", unitNo=unitNo)
  REWIND (unitNo)
  nlines = 0
  firstLine = ""
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) line
    IF (ierr .NE. 0) EXIT readLoop
    nlines = nlines + 1
    IF (nlines .EQ. 1) firstLine = line
  END DO readLoop
  CLOSE (unitNo)
  CALL OK(INDEX(firstLine, "XMLFile is Initiated") .GT. 0, &
          "Display: initiated")
  CALL OK(nlines .GT. 15, "Display: state and root are written")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
