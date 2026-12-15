!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display an XMLTag on a unit
!
! XMLTag Display writes msg on the first line, then the tag in the same
! layout as Export with no indent. The default unit is stdout. This test
! writes to a scratch file and reads the records back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: an element with an attribute and content
BLOCK
  TYPE(XMLTag_) :: obj
  CHARACTER(64) :: lines(4)
  CHARACTER(256) :: msg
  INTEGER(I4B) :: unitNo, ierr

  CALL obj%Set(name=String("a"), attrName=String("x"), &
               attrValue=String("1"), content=String("hi"))
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display(msg="my tag", unitNo=unitNo)
  REWIND (unitNo)
  lines = ""
  READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) lines
  CLOSE (unitNo)
  CALL OK(ierr .EQ. 0, "Display: four lines written")
  CALL OK(lines(1) .EQ. 'my tag', "Display: msg")
  CALL OK(lines(2) .EQ. '<a x="1">', "Display: start tag")
  CALL OK(lines(3) .EQ. '  hi', "Display: content")
  CALL OK(lines(4) .EQ. '</a>', "Display: end tag")
END BLOCK

! Test 2: a tag without a name writes nothing
BLOCK
  TYPE(XMLTag_) :: obj
  CHARACTER(64) :: line
  CHARACTER(256) :: msg
  INTEGER(I4B) :: unitNo, ierr

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display(msg="empty", unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) line
  CLOSE (unitNo)
  CALL OK(ierr .NE. 0, "Display (no name): nothing written")
END BLOCK

END PROGRAM main
