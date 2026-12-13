!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the user types with GetTotalUserTypes
!
! The test writes a module with three user types (plain, extended and
! abstract) and one commented-out type. It reads the MODULE line and
! then counts the types.
!
! The tests check that:
!
! - the three types are counted and the commented type is not,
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

CHARACTER(*), PARAMETER :: fname = "GetTotalUserTypes_test_1.txt"
CHARACTER(32), PARAMETER :: sample(9) = [CHARACTER(32) :: &
  & "MODULE Foo", &
  & "TYPE :: A_", &
  & "END TYPE A_", &
  & "! TYPE :: Hidden_", &
  & "TYPE, EXTENDS(A_) :: B_", &
  & "END TYPE B_", &
  & "TYPE, ABSTRACT :: C_", &
  & "END TYPE C_", &
  & "END MODULE Foo"]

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

! Test 1: count the types
BLOCK
  ans = obj%GetTotalUserTypes(lineLoc=lineLoc)
  CALL OK(ans .EQ. 3, "three user types")
END BLOCK

! Test 2: the file position is restored
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "TYPE :: A_", "position is restored")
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
