!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Open and close an XMLFile
!
! Open connects the file to a new unit. A file in mode NEW is created
! (status REPLACE); a file in mode READ must exist (status OLD).
! Close disconnects the unit and keeps the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Open creates a NEW file, Close keeps it
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(*), PARAMETER :: fname = "./Open_test_1_out.xml"
  LOGICAL(LGT) :: exists

  CALL obj%Initiate(filename=fname, mode="NEW")
  CALL obj%OPEN()
  CALL OK(obj%IsOpen(), "Open (NEW): IsOpen")
  CALL OK(obj%unitNo .NE. -1, "Open (NEW): unit number is set")
  INQUIRE (FILE=fname, EXIST=exists)
  CALL OK(exists, "Open (NEW): file is created")

  CALL obj%CLOSE()
  CALL OK(.NOT. obj%IsOpen(), "Close (NEW): not IsOpen")
  INQUIRE (FILE=fname, EXIST=exists)
  CALL OK(exists, "Close (NEW): file is kept")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: Open an existing file for reading
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")
  CALL obj%OPEN()
  CALL OK(obj%IsOpen(), "Open (READ): IsOpen")
  CALL obj%CLOSE()
  CALL OK(.NOT. obj%IsOpen(), "Close (READ): not IsOpen")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Close on a file that is not open does nothing
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")
  CALL obj%CLOSE()
  CALL OK(.NOT. obj%IsOpen(), "Close (not open): not IsOpen")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
