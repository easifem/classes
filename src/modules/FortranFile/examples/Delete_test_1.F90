!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Delete the file of a FortranFile_
!
! The tests check that:
!
! - Delete removes an open file from the disk and closes it,
! - Deallocate with delete = .TRUE. removes the file,
! - Deallocate without delete keeps the file,
! - Delete removes a file that is initiated but not open.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Delete_test_1.txt"
TYPE(FortranFile_) :: afile

CALL e%SetQuietMode(math%yes)

! Test 1: Delete an open file
BLOCK
  CALL CreateFile()
  CALL afile%Delete()
  CALL OK(.NOT. afile%IsOpen(), "delete: file closed")
  CALL OK(.NOT. FileExists(), "delete: file removed")
  CALL afile%DEALLOCATE()
END BLOCK

! Test 2: Deallocate with delete
BLOCK
  CALL CreateFile()
  CALL afile%DEALLOCATE(delete=math%yes)
  CALL OK(.NOT. FileExists(), "deallocate(delete): file removed")
END BLOCK

! Test 3: Deallocate without delete
BLOCK
  CALL CreateFile()
  CALL afile%DEALLOCATE()
  CALL OK(FileExists(), "deallocate: file kept")
END BLOCK

! Test 4: Delete a file that is not open
BLOCK
  CALL afile%Initiate(filename=filename, status="old")
  CALL afile%Delete()
  CALL OK(.NOT. FileExists(), "delete: closed file removed")
  CALL afile%DEALLOCATE()
END BLOCK

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CreateFile
!----------------------------------------------------------------------------

! Initiate afile, open it and write one line
SUBROUTINE CreateFile()
  CALL afile%Initiate(filename=filename, status="replace")
  CALL afile%OPEN()
  WRITE (afile%GetUnitNo(), "(A)") "data"
END SUBROUTINE CreateFile

!----------------------------------------------------------------------------
!                                                                 FileExists
!----------------------------------------------------------------------------

! True if the file is on the disk
FUNCTION FileExists() RESULT(ans)
  LOGICAL :: ans
  INQUIRE (FILE=filename, EXIST=ans)
END FUNCTION FileExists

END PROGRAM main
