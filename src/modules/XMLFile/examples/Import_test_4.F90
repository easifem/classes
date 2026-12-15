!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import with an XMLFile that is already initiated
!
! An initiated object reads the file given to Initiate, so Import needs
! no filename. In a debug build Import raises an error for a different
! filename, for a missing filename, and for a closed file in mode NEW.
! The test turns off stop-on-error, so the program goes on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: inFile = "./XMLFile_data_2.xml"
CHARACTER(*), PARAMETER :: otherFile = "./XMLFile_data_1.xml"
CHARACTER(*), PARAMETER :: newFile = "./Import_test_4_new.xml"
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

! Test 1: Import without filename reads the file given to Initiate
BLOCK
  TYPE(XMLFile_) :: obj

  CALL obj%Initiate(filename=inFile, mode="READ")
  CALL obj%IMPORT()
  CALL OK(obj%root%name == "a", "Import without filename: root name")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: the filename given to Initiate is accepted
BLOCK
  TYPE(XMLFile_) :: obj

  CALL obj%Initiate(filename=inFile, mode="READ")
  CALL obj%IMPORT(filename=inFile)
  CALL OK(obj%root%name == "a", "Import with the same filename: root name")
  CALL obj%DEALLOCATE()
END BLOCK

CALL e%SetStopOnError(math%no)

! Test 3: a different filename is an error
BLOCK
  TYPE(XMLFile_) :: obj

  CALL obj%Initiate(filename=inFile, mode="READ")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%IMPORT(filename=otherFile)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Import with another filename: error")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: a missing filename is an error when obj is not initiated
BLOCK
  TYPE(XMLFile_) :: obj

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%IMPORT()
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Import without filename, not initiated: error")
  CALL OK(.NOT. obj%isInitiated, "Import: obj is still not initiated")
END BLOCK

! Test 5: mode NEW is an error, and the file keeps its text
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(16) :: line
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, ierr

  OPEN (NEWUNIT=unitNo, FILE=newFile, STATUS="REPLACE", ACTION="WRITE")
  WRITE (unitNo, "(A)") "<a>x</a>"
  CLOSE (unitNo)

  CALL obj%Initiate(filename=newFile, mode="NEW")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%IMPORT(filename=newFile)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Import in mode NEW: error")
  CALL obj%DEALLOCATE()

  line = ""
  OPEN (NEWUNIT=unitNo, FILE=newFile, STATUS="OLD", ACTION="READ")
  READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=iomsg) line
  CLOSE (unitNo, STATUS="DELETE")
  CALL OK(ierr .EQ. 0 .AND. line .EQ. "<a>x</a>", &
          "Import in mode NEW: the file is not emptied")
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main
