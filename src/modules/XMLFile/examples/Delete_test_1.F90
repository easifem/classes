!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Delete the file of an XMLFile
!
! Delete closes the unit with status DELETE. If the file is not open,
! Delete opens it first. The object stays initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Delete an open file
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(*), PARAMETER :: fname = "./Delete_test_1_out.xml"
  LOGICAL(LGT) :: exists

  CALL obj%Initiate(filename=fname, mode="NEW")
  CALL obj%OPEN()
  WRITE (obj%unitNo, "(A)") "<a>x</a>"
  CALL obj%Delete()

  CALL OK(.NOT. obj%IsOpen(), "Delete (open): not IsOpen")
  CALL OK(obj%isInitiated, "Delete (open): still isInitiated")
  INQUIRE (FILE=fname, EXIST=exists)
  CALL OK(.NOT. exists, "Delete (open): file is deleted")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Delete a file that is not open
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(*), PARAMETER :: fname = "./Delete_test_1_out2.xml"
  LOGICAL(LGT) :: exists

  CALL obj%Initiate(filename=fname, mode="NEW")
  CALL obj%OPEN()
  CALL obj%CLOSE()
  CALL obj%Delete()

  CALL OK(.NOT. obj%IsOpen(), "Delete (closed): not IsOpen")
  INQUIRE (FILE=fname, EXIST=exists)
  CALL OK(.NOT. exists, "Delete (closed): file is deleted")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
