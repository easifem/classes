!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the declarations of a procedure with ReadArgInProcedure
!
! The test writes an interface for a function with two dummy arguments
! and a result. The first argument has a doc comment; the second
! argument and the result have none. It reads the INTERFACE and
! FUNCTION lines and then the declarations one by one.
!
! The tests check that:
!
! - a declaration with a doc comment is read, with isFound true,
! - a declaration without a doc comment is read, with isFound true,
! - after the last declaration the END FUNCTION line is read next.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadArgInProcedure_test_1.txt"
CHARACTER(48), PARAMETER :: sample(8) = [CHARACTER(48) :: &
  & "INTERFACE", &
  & "  MODULE FUNCTION f(obj, n) RESULT(ans)", &
  & "    CLASS(Foo_), INTENT(IN) :: obj", &
  & "    !! the object", &
  & "    INTEGER(I4B), INTENT(IN) :: n", &
  & "    LOGICAL(LGT) :: ans", &
  & "  END FUNCTION f", &
  & "END INTERFACE"]

TYPE(FortranModuleFile_) :: obj
TYPE(ProcedureEntry_) :: val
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
CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                         numLineRead=numLineRead, isFound=isFound, &
                         readSingleLine=math%no)

! Test 1: an argument with a doc comment
BLOCK
  CALL obj%ReadArgInProcedure(val=val, lineLoc=lineLoc, &
                              numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "argument with doc: isFound")
END BLOCK

! Test 2: an argument without a doc comment
BLOCK
  CALL obj%ReadArgInProcedure(val=val, lineLoc=lineLoc, &
                              numLineRead=numLineRead, isFound=isFound)
  CALL OK(isFound, "argument without doc: isFound")
END BLOCK

! Test 3: the result, then END FUNCTION
BLOCK
  CALL obj%ReadArgInProcedure(val=val, lineLoc=lineLoc, &
                              numLineRead=numLineRead, isFound=isFound)
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "END FUNCTION f", &
          "END FUNCTION is read next")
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
