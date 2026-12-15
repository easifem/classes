!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export an XMLTag and its children to a unit
!
! XMLTag Export writes the tag over several records, indented by
! 2 * nindent blanks. It wraps attribute values in double quotes, so
! store them without quotes. An element with content puts the content
! on its own line. An element without content and children is written
! as <name/>.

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
  CHARACTER(64) :: lines(3)
  INTEGER(I4B) :: unitNo

  CALL obj%Set(name=String("a"), attrName=String("x"), &
               attrValue=String("1"), content=String("hi"))
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Export(unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)") lines
  CLOSE (unitNo)
  CALL OK(lines(1) .EQ. '<a x="1">', "Export: start tag")
  CALL OK(lines(2) .EQ. '  hi', "Export: content")
  CALL OK(lines(3) .EQ. '</a>', "Export: end tag")
END BLOCK

! Test 2: an empty element with nindent = 1
BLOCK
  TYPE(XMLTag_) :: obj
  CHARACTER(64) :: line
  INTEGER(I4B) :: unitNo

  CALL obj%SetName(String("b"))
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Export(unitNo=unitNo, nindent=1)
  REWIND (unitNo)
  READ (unitNo, "(A)") line
  CLOSE (unitNo)
  CALL OK(line .EQ. '  <b/>', "Export: empty element, nindent = 1")
END BLOCK

! Test 3: an element with children
BLOCK
  TYPE(XMLTag_), TARGET :: obj
  TYPE(XMLTag_), POINTER :: kids(:)
  CHARACTER(64) :: lines(4)
  INTEGER(I4B) :: unitNo

  CALL obj%SetName(String("root"))
  ALLOCATE (kids(2))
  CALL kids(1)%SetName(String("b"))
  CALL kids(2)%SetName(String("c"))
  CALL obj%SetChildren(kids)
  DEALLOCATE (kids)

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Export(unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)") lines
  CLOSE (unitNo)
  CALL OK(lines(1) .EQ. '<root>', "Export (children): start tag")
  CALL OK(lines(2) .EQ. '  <b/>', "Export (children): child 1")
  CALL OK(lines(3) .EQ. '  <c/>', "Export (children): child 2")
  CALL OK(lines(4) .EQ. '</root>', "Export (children): end tag")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
