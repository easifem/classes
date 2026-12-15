!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Attribute values have one form in all routines of XMLTag
!
! Attribute values are stored without quotes. Import removes the quotes.
! StartTag, SelfClosingTag, Stringify and Export add them. So a tag from
! a file can be written with StartTag, and a tag made with Set gives the
! same text with Stringify and Export.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: StartTag and SelfClosingTag of a tag that Import read
BLOCK
  TYPE(XMLFile_) :: obj

  CALL obj%IMPORT(filename="./XMLFile_data_1.xml")
  CALL OK(obj%root%StartTag() .EQ. &
          '<VTKFile type="UnstructuredGrid" version="0.1">', &
          "StartTag after Import")
  CALL OK(obj%root%SelfClosingTag() .EQ. &
          '<VTKFile type="UnstructuredGrid" version="0.1"/>', &
          "SelfClosingTag after Import")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Stringify and Export write the same text. Blanks at the end of
! a value and an empty value are kept.
BLOCK
  TYPE(XMLTag_) :: obj
  CHARACTER(64) :: line
  INTEGER(I4B) :: unitNo

  CALL obj%Set(name=String("a"), &
               attrNames=[String("x"), String("y"), String("z")], &
               attrValues=[String("1"), String("2 "), String("")], &
               isSelfClosing=math%yes)
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Export(unitNo=unitNo)
  REWIND (unitNo)
  READ (unitNo, "(A)") line
  CLOSE (unitNo)
  CALL OK(obj%Stringify() .EQ. '<a x="1" y="2 " z=""/>', &
          "Stringify: values in quotes")
  CALL OK(line .EQ. obj%Stringify(), "Export: same text as Stringify")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
