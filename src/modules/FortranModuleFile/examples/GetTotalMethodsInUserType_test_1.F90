!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the bindings of a user type
!
! The test writes a user type with one component and, after CONTAINS,
! a PRIVATE statement, a PROCEDURE binding, a GENERIC binding and a
! FINAL binding. It reads up to CONTAINS and then counts the bindings.
!
! The tests check that:
!
! - the PROCEDURE, GENERIC and FINAL bindings are counted, and the
!   PRIVATE statement is not,
! - the file is left where it was before the call.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "GetTotalMethodsInUserType_test_1.txt"
CHARACTER(40), PARAMETER :: sample(9) = [CHARACTER(40) :: &
  & "TYPE :: A_", &
  & "  INTEGER :: n", &
  & "CONTAINS", &
  & "  PRIVATE", &
  & "  PROCEDURE :: Run => obj_Run", &
  & "  !! doc of Run", &
  & "  GENERIC :: Go => Run", &
  & "  FINAL :: obj_Final", &
  & "END TYPE A_"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, ans
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

! Test 1: count the bindings
BLOCK
  ans = obj%GetTotalMethodsInUserType()
  CALL OK(ans .EQ. 3, "PROCEDURE, GENERIC and FINAL are counted")
END BLOCK

! Test 2: the file position is restored
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "CONTAINS", "position is restored")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, ii

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO ii = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(ii))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
