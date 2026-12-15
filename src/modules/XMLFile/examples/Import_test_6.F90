!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import keeps the content of a file that Export wrote
!
! Export writes the content of an element on its own indented line.
! Import removes this line ending and indent, so the content does not
! change when you export a file and import it again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
USE XMLFile_Class, ONLY: XMLTag_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "./Import_test_6_out.xml"
TYPE(XMLFile_) :: obj, copy
CLASS(XMLTag_), POINTER :: kids(:), grandKids(:)

CALL e%SetQuietMode(math%yes)

CALL obj%IMPORT(filename="./XMLFile_data_1.xml")
CALL obj%Export(filename=outFile)
CALL copy%IMPORT(filename=outFile)

! Test 1: content of a child and of a grandchild of root
BLOCK
  kids => copy%root%GetChildrenPointer()
  CALL OK(kids(2)%GetContent() == "hello", &
          "Import exported file: FieldData content")
  grandKids => kids(1)%GetChildrenPointer()
  CALL OK(grandKids(1)%GetContent() == "1.0 2.0", &
          "Import exported file: Points content")
  NULLIFY (kids, grandKids)
END BLOCK

CALL copy%DEALLOCATE(delete=math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main
