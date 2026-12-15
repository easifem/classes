!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read an XML declaration that is longer than 512 characters
!
! ParseXMLDeclaration reads the first tag in blocks of 512 characters.
! Each test writes a declaration with many blanks between the version and
! the encoding. The number of blanks sets where a block ends. Export
! writes the stored values back, so the test reads them from the exported
! file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: inFile = "./ParseXMLDecl_test_3_in.xml"
CHARACTER(*), PARAMETER :: outFile = "./ParseXMLDecl_test_3_out.xml"
! 19 characters
CHARACTER(*), PARAMETER :: head = '<?xml version="1.1"'
! 21 characters
CHARACTER(*), PARAMETER :: tail = 'encoding="US-ASCII"?>'

CALL e%SetQuietMode(math%yes)

! Test 1: 520 characters, the first block ends after "US-"
CALL CheckDeclaration(nblank=480_I4B, msg="520 characters")

! Test 2: 512 characters, the closing ">" is the last one of the block
CALL CheckDeclaration(nblank=472_I4B, msg="512 characters")

! Test 3: 513 characters, the closing ">" is alone in the second block
CALL CheckDeclaration(nblank=473_I4B, msg="513 characters")

! Test 4: 1032 characters, the second block ends after "US-"
CALL CheckDeclaration(nblank=992_I4B, msg="1032 characters")

CONTAINS

SUBROUTINE CheckDeclaration(nblank, msg)
  INTEGER(I4B), INTENT(IN) :: nblank
  CHARACTER(*), INTENT(IN) :: msg

  TYPE(XMLFile_) :: obj
  CHARACTER(64) :: line
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=inFile, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitNo, "(A)") head//REPEAT(" ", nblank)//tail
  WRITE (unitNo, "(A)") "<a>x</a>"
  CLOSE (unitNo)

  CALL obj%Initiate(filename=inFile, mode="READ")
  CALL obj%OPEN()
  CALL obj%ParseXMLDeclaration()
  CALL obj%Export(filename=outFile)
  CALL obj%DEALLOCATE()

  OPEN (NEWUNIT=unitNo, FILE=outFile, STATUS="OLD", ACTION="READ")
  READ (unitNo, "(A)") line
  CLOSE (unitNo, STATUS="DELETE")
  OPEN (NEWUNIT=unitNo, FILE=inFile, STATUS="OLD", ACTION="READ")
  CLOSE (unitNo, STATUS="DELETE")

  CALL OK(line .EQ. '<?xml version="1.1" encoding="US-ASCII"?>', &
          "ParseXMLDeclaration: "//msg)
END SUBROUTINE CheckDeclaration

END PROGRAM main
