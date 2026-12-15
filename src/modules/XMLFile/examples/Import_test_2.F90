!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import an XML file with the classes that extend XMLFile
!
! VTKFile_ and PVDFile_ inherit Import from XMLFile_. Import builds the
! same tree of tags for them. It only reads the file, and closes it
! without writing the end tags of these classes.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PVDFile_Class, ONLY: PVDFile_
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_
USE XMLFile_Class, ONLY: XMLFile_
USE XMLFile_Class, ONLY: XMLTag_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./XMLFile_data_1.xml"
TYPE(VTKFile_) :: vtk
TYPE(PVDFile_) :: pvd

CALL e%SetQuietMode(math%yes)

! Test 1: Import with a VTKFile_ object
BLOCK
  CALL vtk%IMPORT(filename=filename)
  CALL CheckTree(vtk, "Import VTKFile_")
  CALL vtk%DEALLOCATE()
END BLOCK

! Test 2: Import with a PVDFile_ object
BLOCK
  CALL pvd%IMPORT(filename=filename)
  CALL CheckTree(pvd, "Import PVDFile_")
  CALL pvd%DEALLOCATE()
END BLOCK

CONTAINS

SUBROUTINE CheckTree(obj, msg)
  CLASS(XMLFile_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: msg

  CLASS(XMLTag_), POINTER :: kids(:)

  CALL OK(obj%isInitiated, msg//": isInitiated")
  CALL OK(.NOT. obj%IsOpen(), msg//": file is closed")
  CALL OK(obj%root%name == "VTKFile", msg//": root name")

  kids => obj%root%GetChildrenPointer()
  CALL OK(SIZE(kids) .EQ. 2, msg//": root has 2 children")
  CALL OK(kids(1)%name == "Piece", msg//": child 1 is Piece")
  CALL OK(kids(2)%name == "FieldData", msg//": child 2 is FieldData")
  CALL OK(kids(2)%GetContent() == "hello", msg//": FieldData content")
  NULLIFY (kids)
END SUBROUTINE CheckTree

END PROGRAM main
