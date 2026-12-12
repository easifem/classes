!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the XML declaration of an open XMLFile
!
! ParseXMLDeclaration reads the first tag of the open file. If it is
! the XML declaration, it stores the version, encoding and standalone
! flag. Export writes the stored version back, so this test reads it
! from the exported file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj
CHARACTER(*), PARAMETER :: outFile = "./ParseXMLDecl_test_1_out.xml"

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./XMLFile_data_2.xml", mode="READ")
CALL obj%OPEN()
CALL obj%ParseXMLDeclaration()

! Test 1: the file stays open (encoding UTF-8 needs no reopen)
BLOCK
  CALL OK(obj%IsOpen(), "ParseXMLDeclaration: file is still open")
END BLOCK

! Test 2: the version 1.1 of the declaration is stored
BLOCK
  CHARACTER(64) :: line
  INTEGER(I4B) :: unitNo

  CALL obj%Export(filename=outFile)
  OPEN (NEWUNIT=unitNo, FILE=outFile, STATUS="OLD", ACTION="READ")
  READ (unitNo, "(A)") line
  CLOSE (unitNo, STATUS="DELETE")
  CALL OK(line .EQ. '<?xml version="1.1" encoding="UTF-8"?>', &
          "ParseXMLDeclaration: version and encoding")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
