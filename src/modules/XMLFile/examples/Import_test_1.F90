!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import an XML file into the tag tree of an XMLFile
!
! Import initiates the object in mode READ (if needed), opens the
! file, reads the XML declaration and builds the tree of tags under
! root. Attribute values are stored without quotes. After Import the
! file is closed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
USE XMLFile_Class, ONLY: XMLTag_
IMPLICIT NONE

TYPE(XMLFile_) :: obj
CLASS(XMLTag_), POINTER :: kids(:), grandKids(:), parent

CALL e%SetQuietMode(math%yes)

CALL obj%IMPORT(filename="./XMLFile_data_1.xml")

! Test 1: state of the file after Import
BLOCK
  CALL OK(obj%isInitiated, "Import: isInitiated")
  CALL OK(obj%IsRead(), "Import: IsRead")
  CALL OK(.NOT. obj%IsOpen(), "Import: file is closed after Import")
END BLOCK

! Test 2: the root tag and its attributes
BLOCK
  TYPE(String) :: val
  CALL OK(obj%root%name == "VTKFile", "Import: root name")
  CALL obj%root%GetAttributeValue(name=String("type"), value=val)
  CALL OK(val == "UnstructuredGrid", "Import: root attribute type")
  CALL obj%root%GetAttributeValue(name=String("version"), value=val)
  CALL OK(val == "0.1", "Import: root attribute version")
  CALL OK(.NOT. obj%root%HasParent(), "Import: root has no parent")
END BLOCK

! Test 3: the children of root
BLOCK
  TYPE(String) :: val
  CALL OK(obj%root%HasChildren(), "Import: root has children")
  kids => obj%root%GetChildrenPointer()
  CALL OK(SIZE(kids) .EQ. 2, "Import: root has 2 children")
  CALL OK(kids(1)%name == "Piece", "Import: child 1 is Piece")
  CALL OK(kids(2)%name == "FieldData", "Import: child 2 is FieldData")
  CALL kids(1)%GetAttributeValue(name=String("NumberOfPoints"), &
                                 value=val)
  CALL OK(val == "4", "Import: Piece attribute NumberOfPoints")
  CALL OK(kids(2)%GetContent() == "hello", "Import: FieldData content")
  CALL OK(kids(1)%HasParent(), "Import: Piece has a parent")
  parent => kids(1)%GetParentPointer()
  CALL OK(parent%name == "VTKFile", "Import: parent of Piece is root")
END BLOCK

! Test 4: the grandchildren (an element with content, an empty element)
BLOCK
  grandKids => kids(1)%GetChildrenPointer()
  CALL OK(SIZE(grandKids) .EQ. 2, "Import: Piece has 2 children")
  CALL OK(grandKids(1)%name == "Points", "Import: grandchild 1 name")
  CALL OK(grandKids(1)%GetContent() == "1.0 2.0", &
          "Import: Points content")
  CALL OK(grandKids(2)%name == "Cells", "Import: grandchild 2 name")
  CALL OK(grandKids(2)%IsEmpty(), "Import: Cells is empty")
END BLOCK

NULLIFY (kids, grandKids, parent)
CALL obj%DEALLOCATE()
END PROGRAM main
