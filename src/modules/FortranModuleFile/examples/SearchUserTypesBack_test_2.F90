!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Find an indented user type on the first line, moving backward
!
! The test writes a file with an indented user type on the first line.
! It reads the whole file and then searches backward.
!
! The tests check that:
!
! - the definition on the first line is found, without leading spaces,
! - at the start of the file nothing is found and caseType is 0.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchUserTypesBack_test_2.txt"
CHARACTER(32), PARAMETER :: sample(3) = [CHARACTER(32) :: &
  & "  TYPE :: A_", &
  & "    INTEGER :: n", &
  & "  END TYPE A_"]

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

! Test 1: an indented type on the first line
BLOCK
  CALL obj%SearchUserTypesBack(aline=aline, lineLoc=lineLoc, &
                               numLineRead=numLineRead, &
                               isFound=isFound, caseType=caseType)
  CALL OK(isFound, "type on the first line is found")
  CALL OK(caseType .EQ. 1, "caseType is 1")
  CALL OK(aline%chars() .EQ. "TYPE :: A_", "aline has no leading spaces")
  CALL OK(lineLoc .EQ. 0, "lineLoc at the start of the file")
  CALL OK(numLineRead .EQ. 3, "three lines read")
END BLOCK

! Test 2: search again, there is no line before the current position
BLOCK
  CALL obj%SearchUserTypesBack(aline=aline, lineLoc=lineLoc, &
                               numLineRead=numLineRead, &
                               isFound=isFound, caseType=caseType)
  CALL OK(.NOT. isFound, "start of file: isFound is false")
  CALL OK(caseType .EQ. 0, "start of file: caseType is 0")
  CALL OK(lineLoc .EQ. 0, "start of file: lineLoc is 0")
  CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
  CALL OK(aline%chars() .EQ. "  TYPE :: A_", "next read gives line 1")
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
