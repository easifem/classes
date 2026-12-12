!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write an XMLTag to a unit
!
! Write writes Stringify(...) followed by endRecord as one record. It
! takes the same flags as Stringify. This test writes to a scratch
! file and reads the records back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLTag_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

CALL obj%Set(name=String("a"), attrName=String("x"), &
             attrValue=String('"1"'), content=String("hi"))
OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
      ACTION="READWRITE")

! Test 1: the whole element, then the start tag with an end record
BLOCK
  CHARACTER(64) :: line1, line2
  CALL obj%WRITE(unitNo=unitNo)
  CALL obj%WRITE(unitNo=unitNo, onlyStart=math%yes, endRecord="!")
  REWIND (unitNo)
  READ (unitNo, "(A)") line1
  READ (unitNo, "(A)") line2
  CALL OK(line1 .EQ. '<a x="1">hi</a>', "Write: whole element")
  CALL OK(line2 .EQ. '<a x="1">!', "Write (onlyStart, endRecord)")
END BLOCK

CLOSE (unitNo)
CALL obj%DEALLOCATE()
END PROGRAM main
