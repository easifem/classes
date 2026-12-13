!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the USE statements with ReadUseStatements
!
! The test writes the USE lines of a module, with one module used
! twice (one imported item per line, as in EASIFEM sources), a comment
! between them, then IMPLICIT NONE and a declaration.
!
! The tests check that:
!
! - every used module is listed in moduleUsed, without the ONLY list,
! - a module used on two lines is listed once,
! - the reading stops at IMPLICIT NONE.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadUseStatements_test_1.txt"
CHARACTER(24), PARAMETER :: sample(6) = [CHARACTER(24) :: &
  & "USE A_Class, ONLY: x", &
  & "USE B_Class", &
  & "! comment", &
  & "USE A_Class, ONLY: y", &
  & "IMPLICIT NONE", &
  & "INTEGER :: n"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

CALL obj%ReadUseStatements(lineLoc=lineLoc, numLineRead=numLineRead)

! Test 1: the used modules
BLOCK
  CALL OK(INDEX(obj%moduleUsed%chars(), "A_Class") .GT. 0 .AND. &
          INDEX(obj%moduleUsed%chars(), "B_Class") .GT. 0, &
          "A_Class and B_Class are listed")
  CALL OK(INDEX(obj%moduleUsed%chars(), "ONLY") .EQ. 0, &
          "the ONLY list is removed")
END BLOCK

! Test 2: a module used twice is listed once
BLOCK
  CALL OK(obj%moduleUsed%COUNT("A_Class") .EQ. 1, &
          "A_Class is listed once")
END BLOCK

! Test 3: stop at IMPLICIT NONE
BLOCK
  CALL OK(lineLoc .EQ. 5, "lineLoc at IMPLICIT NONE")
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "INTEGER :: n", "declaration is read next")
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
