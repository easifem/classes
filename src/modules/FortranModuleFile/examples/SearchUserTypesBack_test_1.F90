!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find user type definitions, moving backward
!
! The test writes a file with three user types: a plain type, an
! extended type and an abstract type. It reads the whole file and then
! searches backward.
!
! The tests check that:
!
! - the definitions are found in reverse order, with caseType 3, 2
!   and 1, and the file is left just before each definition,
! - before the first definition isFound is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchUserTypesBack_test_1.txt"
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
INTEGER(I4B) :: lineLoc, numLineRead, caseType, iline, iostat
LOGICAL(LGT) :: isFound
CHARACTER(256) :: iomsg

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0
DO iline = 1, SIZE(sample)
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  lineLoc = lineLoc + 1
END DO

! Test 1: abstract type
BLOCK
  CALL obj%SearchUserTypesBack(aline=aline, lineLoc=lineLoc, &
                               numLineRead=numLineRead, &
                               isFound=isFound, caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 3, "TYPE, ABSTRACT found first")
  CALL OK(lineLoc .EQ. 5, "lineLoc before TYPE, ABSTRACT")
END BLOCK

! Test 2: extended type
BLOCK
  CALL obj%SearchUserTypesBack(aline=aline, lineLoc=lineLoc, &
                               numLineRead=numLineRead, &
                               isFound=isFound, caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 2, "TYPE, EXTENDS found next")
  CALL OK(lineLoc .EQ. 3, "lineLoc before TYPE, EXTENDS")
END BLOCK

! Test 3: plain type
BLOCK
  CALL obj%SearchUserTypesBack(aline=aline, lineLoc=lineLoc, &
                               numLineRead=numLineRead, &
                               isFound=isFound, caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 1, "TYPE :: found last")
  CALL OK(lineLoc .EQ. 1, "lineLoc before TYPE ::")
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL OK(aline%chars() .EQ. "TYPE :: A_", "next read gives TYPE ::")
  CALL obj%BACKSPACE()
END BLOCK

! Test 4: nothing before the first type
BLOCK
  CALL obj%SearchUserTypesBack(aline=aline, lineLoc=lineLoc, &
                               numLineRead=numLineRead, &
                               isFound=isFound, caseType=caseType)
  CALL OK(.NOT. isFound .AND. lineLoc .EQ. 0, &
          "start of file: isFound is false")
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
