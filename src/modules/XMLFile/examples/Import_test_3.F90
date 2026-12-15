!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import an XML file with empty elements such as <b/>
!
! An empty element can have no blank before its closing "/>". Export
! writes empty elements in this form, so an exported file can be
! imported again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
USE XMLFile_Class, ONLY: XMLTag_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "./Import_test_3_out.xml"

CALL e%SetQuietMode(math%yes)

! Test 1: empty elements without and with an attribute
BLOCK
  TYPE(XMLFile_) :: obj
  CLASS(XMLTag_), POINTER :: kids(:)
  TYPE(String) :: val

  CALL obj%IMPORT(filename="./XMLFile_data_4.xml")
  kids => obj%root%GetChildrenPointer()
  CALL OK(SIZE(kids) .EQ. 2, "Import: root has 2 children")
  CALL OK(kids(1)%name == "b", "Import: name of <b/>")
  CALL OK(kids(1)%IsEmpty(), "Import: <b/> is empty")
  CALL OK(kids(2)%name == "c", "Import: name of <c x=../>")
  CALL kids(2)%GetAttributeValue(name=String("x"), value=val)
  CALL OK(val == "1", "Import: attribute of <c x=../>")
  NULLIFY (kids)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: import a file that Export wrote
BLOCK
  TYPE(XMLFile_) :: obj, copy
  CLASS(XMLTag_), POINTER :: kids(:), grandKids(:)

  CALL obj%IMPORT(filename="./XMLFile_data_1.xml")
  CALL obj%Export(filename=outFile)
  CALL copy%IMPORT(filename=outFile)

  CALL OK(copy%root%name == "VTKFile", "Import exported file: root name")
  kids => copy%root%GetChildrenPointer()
  grandKids => kids(1)%GetChildrenPointer()
  CALL OK(SIZE(grandKids) .EQ. 2, "Import exported file: 2 children")
  CALL OK(grandKids(2)%name == "Cells", "Import exported file: <Cells/>")
  NULLIFY (kids, grandKids)

  CALL copy%DEALLOCATE(delete=math%yes)
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
