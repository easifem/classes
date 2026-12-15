!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read the XML declaration of a US-ASCII file
!
! The declaration of XMLFile_data_3.xml has the encoding US-ASCII.
! ParseXMLDeclaration stores this name and keeps the file open. Export
! writes the name back. The file can be imported and opened again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: inFile = "./XMLFile_data_3.xml"
CHARACTER(*), PARAMETER :: outFile = "./ParseXMLDecl_test_2_out.xml"
TYPE(XMLFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the file stays open after ParseXMLDeclaration
BLOCK
  CALL obj%Initiate(filename=inFile, mode="READ")
  CALL obj%OPEN()
  CALL obj%ParseXMLDeclaration()
  CALL OK(obj%IsOpen(), "ParseXMLDeclaration US-ASCII: file is open")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Import reads the tags of the file
BLOCK
  CALL obj%IMPORT(filename=inFile)
  CALL OK(obj%root%name == "a", "Import US-ASCII: root name")
  CALL OK(obj%root%GetContent() == "x", "Import US-ASCII: root content")
END BLOCK

! Test 3: Export writes the stored encoding
BLOCK
  CHARACTER(64) :: line
  INTEGER(I4B) :: unitNo

  CALL obj%Export(filename=outFile)
  OPEN (NEWUNIT=unitNo, FILE=outFile, STATUS="OLD", ACTION="READ")
  READ (unitNo, "(A)") line
  CLOSE (unitNo, STATUS="DELETE")
  CALL OK(line .EQ. '<?xml version="1.0" encoding="US-ASCII"?>', &
          "Export US-ASCII: encoding in the declaration")
END BLOCK

! Test 4: the file opens again when the stored encoding is US-ASCII
BLOCK
  CALL obj%OPEN()
  CALL OK(obj%IsOpen(), "Open US-ASCII: file is open again")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
