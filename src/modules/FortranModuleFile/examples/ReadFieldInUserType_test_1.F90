!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the entries of a user type with ReadFieldInUserType
!
! The test writes a user type with PRIVATE statements, a component
! with a doc comment, a component without one, and a binding after
! CONTAINS. It reads the TYPE line and then the entries one by one.
!
! The tests check that:
!
! - an entry with a doc comment is read, with isFound true,
! - an entry without a doc comment is read, with isFound true,
! - PRIVATE and CONTAINS are skipped, so the binding is read next,
! - after the last entry the END TYPE line is read next.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE UserTypeData_Class, ONLY: UserTypeEntry_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadFieldInUserType_test_1.txt"
CHARACTER(40), PARAMETER :: sample(10) = [CHARACTER(40) :: &
  & "TYPE :: A_", &
  & "  PRIVATE", &
  & "  INTEGER :: n", &
  & "  !! doc of n", &
  & "  REAL :: x", &
  & "CONTAINS", &
  & "  PRIVATE", &
  & "  PROCEDURE :: Run => obj_Run", &
  & "  !! doc of Run", &
  & "END TYPE A_"]

TYPE(FortranModuleFile_) :: obj
TYPE(UserTypeEntry_) :: val
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

! Test 1: a component with a doc comment, after PRIVATE
BLOCK
  CALL obj%ReadFieldInUserType(val=val, lineLoc=lineLoc, &
                               numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "component with doc: isFound")
END BLOCK

! Test 2: a component without a doc comment
BLOCK
  CALL obj%ReadFieldInUserType(val=val, lineLoc=lineLoc, &
                               numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "component without doc: isFound")
END BLOCK

! Test 3: a binding after CONTAINS and PRIVATE
BLOCK
  CALL obj%ReadFieldInUserType(val=val, lineLoc=lineLoc, &
                               numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "binding: isFound")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "END TYPE A_", "END TYPE is read next")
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
