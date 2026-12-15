!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Set the status of a FortranFile_
!
! SetStatus takes the STATUS value of the Fortran OPEN statement, in
! upper or lower case. It sets IsNew and IsOverwrite.
!
! The tests check that:
!
! - OLD gives a file that is not new and not overwritten,
! - NEW gives a new file that is not overwritten,
! - REPLACE, SCRATCH and UNKNOWN give a new file that is overwritten,
! - lower case works.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(7), PARAMETER :: newStatus(3) = &
                           ["REPLACE", "SCRATCH", "UNKNOWN"]
TYPE(FortranFile_) :: afile
INTEGER :: ii
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)
CALL afile%Initiate(filename="SetStatus_test_1.txt")

! Test 1: OLD
BLOCK
  CALL afile%SetStatus("OLD")
  CALL OK((.NOT. afile%IsNew()) .AND. (.NOT. afile%IsOverwrite()), "OLD")
END BLOCK

! Test 2: NEW, then REPLACE, SCRATCH and UNKNOWN
BLOCK
  CALL afile%SetStatus("NEW")
  CALL OK(afile%IsNew() .AND. (.NOT. afile%IsOverwrite()), "NEW")
  isok = .TRUE.
  DO ii = 1, SIZE(newStatus)
    CALL afile%SetStatus("OLD")
    CALL afile%SetStatus(TRIM(newStatus(ii)))
    isok = isok .AND. afile%IsNew() .AND. afile%IsOverwrite()
  END DO
  CALL OK(isok, "REPLACE, SCRATCH, UNKNOWN")
END BLOCK

! Test 3: lower case
BLOCK
  CALL afile%SetStatus("old")
  CALL OK(.NOT. afile%IsNew(), "lower case")
END BLOCK

CALL afile%DEALLOCATE()
END PROGRAM main
