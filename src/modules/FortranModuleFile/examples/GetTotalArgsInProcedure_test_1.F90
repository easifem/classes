!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the declarations of a procedure interface
!
! The test writes an interface for a function with three dummy
! arguments (CLASS, INTEGER and REAL) and a LOGICAL result. It reads
! the INTERFACE and FUNCTION lines and then counts the declarations.
!
! The tests check that:
!
! - the three arguments and the result variable are counted,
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

CHARACTER(*), PARAMETER :: fname = "GetTotalArgsInProcedure_test_1.txt"
CHARACTER(48), PARAMETER :: sample(9) = [CHARACTER(48) :: &
  & "INTERFACE", &
  & "  MODULE FUNCTION f(obj, n, x) RESULT(ans)", &
  & "    CLASS(Foo_), INTENT(IN) :: obj", &
  & "    !! the object", &
  & "    INTEGER(I4B), INTENT(IN) :: n", &
  & "    REAL(DFP), INTENT(IN) :: x(:)", &
  & "    LOGICAL(LGT) :: ans", &
  & "  END FUNCTION f", &
  & "END INTERFACE"]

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

! Test 1: count the declarations
BLOCK
  ans = obj%GetTotalArgsInProcedure()
  CALL OK(ans .EQ. 4, "three arguments and the result")
END BLOCK

! Test 2: the file position is restored
BLOCK
  CALL obj%ReadFortranLine(aline=aline, lineLoc=lineLoc, &
                           numLineRead=numLineRead, isFound=isFound, &
                           readSingleLine=math%no)
  CALL OK(aline%chars() .EQ. "CLASS(Foo_), INTENT(IN) :: obj", &
          "position is restored")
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
