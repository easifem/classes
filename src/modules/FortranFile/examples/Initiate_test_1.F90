!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Initiate a FortranFile_ and read its settings
!
! Initiate stores the settings of the file; it does not open it.
! The getters and the enquiry functions return these settings.
!
! The tests check that:
!
! - the default settings are formatted, sequential, padded, new,
!   overwrite, record length -1,
! - status OLD gives a file that is not new and not overwritten,
! - unformatted direct access stores the record length,
! - Deallocate resets the settings.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE FortranFile_Class, ONLY: FortranFileDeallocate
USE FortranFile_Class, ONLY: FortranFileInitiate
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FortranFile_) :: afile

CALL e%SetQuietMode(math%yes)

! Test 1: default settings
BLOCK
  CALL afile%Initiate(filename="Initiate_test_1.txt")
  CALL OK(afile%IsInitiated(), "default: initiated")
  CALL OK(afile%IsFormatted() .AND. (.NOT. afile%IsDirect()), &
          "default: formatted and sequential")
  CALL OK(afile%IsPadded(), "default: padded")
  CALL OK(afile%IsNew() .AND. afile%IsOverwrite(), &
          "default: new and overwrite")
  CALL OK(afile%IsRead() .AND. afile%IsWrite(), "default: readwrite")
  CALL OK(afile%GetRecLen() .EQ. -1_I4B, "default: record length")
  CALL OK(.NOT. afile%IsOpen(), "default: not opened")
  CALL afile%DEALLOCATE()
END BLOCK

! Test 2: status OLD and action READ
BLOCK
  CALL FortranFileInitiate(obj=afile, filename="Initiate_test_1.txt", &
                           status="old", action="read")
  CALL OK((.NOT. afile%IsNew()) .AND. (.NOT. afile%IsOverwrite()), &
          "old: not new, not overwrite")
  CALL OK(afile%IsRead() .AND. (.NOT. afile%IsWrite()), "old: read only")
  CALL FortranFileDeallocate(afile)
END BLOCK

! Test 3: unformatted direct access with a record length
BLOCK
  CALL afile%Initiate(filename="Initiate_test_1.bin", &
                      access="direct", form="unformatted", recl=16_I4B)
  CALL OK(afile%IsDirect() .AND. (.NOT. afile%IsFormatted()), &
          "direct: unformatted and direct")
  CALL OK(afile%GetRecLen() .EQ. 16_I4B, "direct: record length")
  CALL afile%DEALLOCATE()
END BLOCK

! Test 4: Deallocate resets the settings
BLOCK
  CALL OK((.NOT. afile%IsInitiated()) .AND. &
          (afile%GetRecLen() .EQ. -1_I4B) .AND. &
          (afile%GetUnitNo() .EQ. -1_I4B) .AND. &
          (.NOT. afile%IsDirect()), "deallocate: settings reset")
END BLOCK

END PROGRAM main
