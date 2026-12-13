!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a PVDFile
!
! Deallocate closes the file and resets the object, so it can be
! initiated again. If the file is still open, Deallocate first calls
! Close, which writes the end tags. With delete=.TRUE. it deletes
! the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE PVDFile_Class, ONLY: PVDFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Deallocate_test_1.pvd"
TYPE(PVDFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate of an open file closes it and writes end tags
BLOCK
  CALL obj%InitiatePVDFile(filename=filename, mode="NEW")
  CALL obj%DEALLOCATE()

  CALL OK(.NOT. obj%isInitiated, "Deallocate: not initiated")
  CALL OK(.NOT. obj%IsOpen(), "Deallocate: file is closed")
  CALL OK(FindLine(filename, '</Collection>') .GT. 0, &
          "Deallocate: </Collection> is written")
  CALL OK(FindLine(filename, '</VTKFile>') .GT. 0, &
          "Deallocate: </VTKFile> is written")
END BLOCK

! Test 2: the object can be initiated again after Deallocate
BLOCK
  CALL obj%InitiatePVDFile(filename=filename, mode="NEW")
  CALL OK(obj%isInitiated, "Deallocate: initiate again")
  CALL obj%CLOSE()
END BLOCK

! Test 3: delete=.TRUE. deletes the file
BLOCK
  LOGICAL(LGT) :: exists

  CALL obj%DEALLOCATE(delete=math%yes)
  INQUIRE (FILE=filename, EXIST=exists)
  CALL OK(.NOT. exists, "Deallocate(delete=.TRUE.): file deleted")
  CALL OK(.NOT. obj%isInitiated, &
          "Deallocate(delete=.TRUE.): not initiated")
END BLOCK

CONTAINS

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, lineNo

  ans = 0
  lineNo = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    lineNo = lineNo + 1
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = lineNo
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

END PROGRAM main
