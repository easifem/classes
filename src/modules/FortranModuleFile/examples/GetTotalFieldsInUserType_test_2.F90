!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Count components next to preprocessor lines
!
! The test writes a user type with the statements SEQUENCE and PRIVATE,
! a COMPLEX component, a CHARACTER component without a length, and an
! INTEGER component between #ifdef and #endif. It reads the TYPE line
! and then counts the components.
!
! The tests check that:
!
! - the three components are counted, and the SEQUENCE, PRIVATE and
!   preprocessor lines are not,
! - ReadFieldInUserType reads as many entries, so the END TYPE line is
!   left after the last `#endif`.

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

CHARACTER(*), PARAMETER :: fname = "GetTotalFieldsInUserType_test_2.txt"
CHARACTER(40), PARAMETER :: sample(9) = [CHARACTER(40) :: &
  & "TYPE :: A_", &
  & "  SEQUENCE", &
  & "  PRIVATE", &
  & "  COMPLEX :: z", &
  & "  CHARACTER :: c", &
  & "#ifdef USE_FOO", &
  & "  INTEGER :: n", &
  & "#endif", &
  & "END TYPE A_"]

TYPE(FortranModuleFile_) :: obj
TYPE(UserTypeEntry_) :: val
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, ans, ii
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

! Test 1: count the components
BLOCK
  ans = obj%GetTotalFieldsInUserType()
  CALL OK(ans .EQ. 3, "three components")
END BLOCK

! Test 2: the reader agrees with the count
BLOCK
  DO ii = 1, ans
    CALL obj%ReadFieldInUserType(val=val, lineLoc=lineLoc, &
                                 numLineRead=numLineRead, isFound=isFound)
  END DO
  CALL OK(lineLoc .EQ. 7, "the last entry is INTEGER :: n")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "#endif", "#endif is read next")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, jj

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO jj = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(jj))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
