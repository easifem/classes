!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Open a FortranFile_ with status NEW and SCRATCH
!
! Status NEW creates a file that must not exist yet. Status SCRATCH
! opens a temporary file without a name.
!
! The tests check that:
!
! - NEW creates a file that does not exist,
! - NEW does not overwrite an existing file,
! - SCRATCH does not create the named file,
! - a scratch file can be written and read,
! - a scratch file opens on a given unit number and with direct access.
!
! Opening an existing file with status NEW raises an error in debug
! builds, so the program turns off StopOnError.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: newfile = "Open_test_3_new.txt"
CHARACTER(*), PARAMETER :: scratchfile = "Open_test_3_scratch.txt"
INTEGER(I4B), PARAMETER :: myUnit = 77
TYPE(FortranFile_) :: afile
CHARACTER(32) :: line
CHARACTER(256) :: iomsg
INTEGER(I4B) :: ioerr, val
LOGICAL :: isthere

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Remove a file left by an earlier run
CALL afile%Initiate(filename=newfile, status="replace")
CALL afile%OPEN()
CALL afile%DEALLOCATE(delete=math%yes)

! Test 1: NEW creates the file
BLOCK
  CALL afile%Initiate(filename=newfile, status="new", action="write")
  CALL afile%OPEN()
  WRITE (afile%GetUnitNo(), "(A)") "hello"
  CALL afile%DEALLOCATE()
  INQUIRE (FILE=newfile, EXIST=isthere)
  CALL OK(isthere, "new: file created")
END BLOCK

! Test 2: NEW does not overwrite the existing file
BLOCK
  CALL afile%Initiate(filename=newfile, unit=myUnit, status="new", &
                      action="write")
  CALL afile%OPEN()
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=newfile, status="old", action="read")
  CALL afile%OPEN()
  line = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line) .EQ. "hello", &
          "new: existing file kept")
  CALL afile%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 3: SCRATCH opens a file without a name
BLOCK
  CALL afile%Initiate(filename=scratchfile, status="scratch")
  CALL afile%OPEN()
  INQUIRE (FILE=scratchfile, EXIST=isthere)
  CALL OK(.NOT. isthere, "scratch: no named file")
  WRITE (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) "temporary"
  CALL OK(ioerr .EQ. 0, "scratch: write")
  CALL afile%REWIND()
  line = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line) .EQ. "temporary", &
          "scratch: read")
  CALL afile%CLOSE()
  CALL OK(.NOT. afile%IsOpen(), "scratch: closed")
  INQUIRE (FILE=scratchfile, EXIST=isthere)
  CALL OK(.NOT. isthere, "scratch: nothing left on disk")
  CALL afile%DEALLOCATE()
END BLOCK

! Test 4: SCRATCH with a given unit, direct access and no format
BLOCK
  CALL afile%Initiate(filename=scratchfile, unit=myUnit, &
                      status="scratch", access="direct", &
                      form="unformatted", recl=4_I4B)
  CALL afile%OPEN()
  CALL OK(afile%GetUnitNo() .EQ. myUnit, "scratch: given unit")
  WRITE (myUnit, REC=2, IOSTAT=ioerr, IOMSG=iomsg) 20_I4B
  CALL OK(ioerr .EQ. 0, "scratch: direct write")
  val = 0
  READ (myUnit, REC=2, IOSTAT=ioerr, IOMSG=iomsg) val
  CALL OK(ioerr .EQ. 0 .AND. val .EQ. 20_I4B, "scratch: direct access")
  CALL afile%DEALLOCATE()
END BLOCK

END PROGRAM main
