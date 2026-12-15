!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Rewind a FortranFile_ opened with position APPEND
!
! A file with one line is written and closed. It is then opened with
! status OLD and position APPEND, and a second line is added.
!
! The tests check that:
!
! - Rewind goes to the start of the file, not to its end,
! - both lines are in the file,
! - Rewind clears the end-of-file flag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Rewind_test_2.txt"
TYPE(FortranFile_) :: afile
CHARACTER(32) :: line
CHARACTER(256) :: iomsg
INTEGER(I4B) :: ioerr

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename=filename, status="replace", action="write")
CALL afile%OPEN()
WRITE (afile%GetUnitNo(), "(A)") "first"
CALL afile%DEALLOCATE()

CALL afile%Initiate(filename=filename, status="old", position="append")
CALL afile%OPEN()
WRITE (afile%GetUnitNo(), "(A)") "second"

! Test 1: Rewind goes to the start of the file
BLOCK
  CALL afile%REWIND()
  line = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line) .EQ. "first", &
          "append: first line")
  line = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line) .EQ. "second", &
          "append: second line")
END BLOCK

! Test 2: Rewind after the end of the file
BLOCK
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line
  CALL OK(IS_IOSTAT_END(ioerr), "end of file reached")
  CALL afile%SetEOFStat(math%yes)
  CALL afile%REWIND()
  CALL OK(.NOT. afile%IsEOF(), "after end: flag cleared")
  line = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line) .EQ. "first", &
          "after end: first line")
END BLOCK

CALL afile%DEALLOCATE(delete=math%yes)
END PROGRAM main
