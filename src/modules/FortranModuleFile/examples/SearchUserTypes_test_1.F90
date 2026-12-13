!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find user type definitions with SearchUserTypes
!
! The test writes a file with three user types: a plain type, an
! extended type and an abstract type. The first line declares a
! component of type String, which is not a type definition.
!
! The tests check that:
!
! - each definition is found in order, with caseType 1, 2 and 3,
! - after the last definition isFound is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchUserTypes_test_1.txt"
CHARACTER(32), PARAMETER :: sample(7) = [CHARACTER(32) :: &
  & "TYPE(String) :: s", &
  & "TYPE :: A_", &
  & "END TYPE A_", &
  & "TYPE, EXTENDS(A_) :: B_", &
  & "END TYPE B_", &
  & "TYPE, ABSTRACT :: C_", &
  & "END TYPE C_"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, caseType
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: plain type
BLOCK
  CALL obj%SearchUserTypes(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 1, "TYPE :: gives caseType 1")
  CALL OK(aline%chars() .EQ. "TYPE :: A_" .AND. lineLoc .EQ. 2, &
          "TYPE :: line and lineLoc")
END BLOCK

! Test 2: extended type
BLOCK
  CALL obj%SearchUserTypes(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 2, "TYPE, EXTENDS gives caseType 2")
  CALL OK(lineLoc .EQ. 4, "TYPE, EXTENDS lineLoc")
END BLOCK

! Test 3: abstract type
BLOCK
  CALL obj%SearchUserTypes(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 3, &
          "TYPE, ABSTRACT gives caseType 3")
  CALL OK(lineLoc .EQ. 6, "TYPE, ABSTRACT lineLoc")
END BLOCK

! Test 4: no more types
BLOCK
  CALL obj%SearchUserTypes(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           caseType=caseType)
  CALL OK(.NOT. isFound, "no more types: isFound is false")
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
