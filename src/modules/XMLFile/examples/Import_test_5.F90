!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import tags with punctuation in their names
!
! A tag name can hold "-", ".", "_" and ":". It cannot hold a backtick.
! Import raises an error for it. The test turns off stop-on-error, so
! the program goes on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
USE XMLFile_Class, ONLY: XMLTag_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Import_test_5_in.xml"

CALL e%SetQuietMode(math%yes)

! Test 1: names with valid punctuation
BLOCK
  TYPE(XMLFile_) :: obj
  CLASS(XMLTag_), POINTER :: kids(:)

  CALL WriteFile("<a.b><c-d.e/><n:f_1.2>x</n:f_1.2></a.b>")
  CALL obj%IMPORT(filename=filename)
  CALL OK(obj%root%name == "a.b", "Import: root name a.b")
  kids => obj%root%GetChildrenPointer()
  CALL OK(SIZE(kids) .EQ. 2, "Import: a.b has 2 children")
  CALL OK(kids(1)%name == "c-d.e", "Import: name c-d.e")
  CALL OK(kids(2)%name == "n:f_1.2", "Import: name n:f_1.2")
  CALL OK(kids(2)%GetContent() == "x", "Import: content of n:f_1.2")
  NULLIFY (kids)
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: a backtick in a name is an error
BLOCK
  TYPE(XMLFile_) :: obj
  INTEGER(I4B) :: nerr

  CALL WriteFile("<a`b>x</a`b>")
  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%IMPORT(filename=filename)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
          "Import: error for a backtick in a name")
  CALL e%SetStopOnError(math%yes)
  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

CONTAINS

SUBROUTINE WriteFile(body)
  CHARACTER(*), INTENT(IN) :: body

  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitNo, "(A)") '<?xml version="1.0" encoding="UTF-8"?>'
  WRITE (unitNo, "(A)") body
  CLOSE (unitNo)
END SUBROUTINE WriteFile

END PROGRAM main
