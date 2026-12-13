!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Rewind a FortranFile_ and read it again
!
! A file is initiated with the default status (REPLACE) and action
! READWRITE. Two lines are written, then the file is rewound and read.
!
! On macOS, Rewind closes and opens the file again. The tests check
! that the lines written before Rewind are still there.
!
! The tests check that:
!
! - after Rewind the first line is read,
! - Rewind keeps the content of the file,
! - FortranFileRewind does the same as the method.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE FortranFile_Class, ONLY: FortranFileRewind
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FortranFile_) :: afile
CHARACTER(32) :: line1, line2
CHARACTER(256) :: iomsg
INTEGER(I4B) :: ioerr

CALL e%SetQuietMode(math%yes)

CALL afile%Initiate(filename="Rewind_test_1.txt")
CALL afile%OPEN()
WRITE (afile%GetUnitNo(), "(A)") "first"
WRITE (afile%GetUnitNo(), "(A)") "second"

! Test 1: after Rewind the two lines are read again
BLOCK
  CALL afile%REWIND()
  line1 = ""
  line2 = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line1
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line1) .EQ. "first", &
          "rewind: first line")
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line2
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line2) .EQ. "second", &
          "rewind: content kept")
END BLOCK

! Test 2: the generic FortranFileRewind
BLOCK
  CALL FortranFileRewind(afile)
  line1 = ""
  READ (afile%GetUnitNo(), "(A)", IOSTAT=ioerr, IOMSG=iomsg) line1
  CALL OK(ioerr .EQ. 0 .AND. TRIM(line1) .EQ. "first", &
          "FortranFileRewind: first line")
  CALL OK(.NOT. afile%IsEOF(), "FortranFileRewind: not EOF")
END BLOCK

CALL afile%DEALLOCATE(delete=math%yes)
END PROGRAM main
