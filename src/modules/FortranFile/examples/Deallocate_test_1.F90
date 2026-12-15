!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Deallocate resets the public components of a FortranFile_
!
! The components comment, separator and delimiter get their values from
! Initiate. Deallocate sets them back to the defaults of the type.
!
! The tests check that:
!
! - Initiate stores the given characters,
! - after Deallocate they are equal to those of a fresh object,
! - the default delimiter is a line feed,
! - Initiate without these arguments then keeps the defaults.

PROGRAM main
USE BaseType, ONLY: fileopt => TypeFileOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranFile_Class, ONLY: FortranFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Deallocate_test_1.txt"
TYPE(FortranFile_) :: afile, fresh

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate stores the characters
BLOCK
  CALL afile%Initiate(filename=filename, comment="!", separator=",", &
                      delimiter=";")
  CALL OK(afile%comment .EQ. "!" .AND. afile%separator .EQ. "," .AND. &
          afile%delimiter .EQ. ";", "initiate: characters stored")
END BLOCK

! Test 2: Deallocate resets them
BLOCK
  CALL afile%DEALLOCATE()
  CALL OK(afile%comment .EQ. fresh%comment, "deallocate: comment")
  CALL OK(afile%separator .EQ. fresh%separator, "deallocate: separator")
  CALL OK(afile%delimiter .EQ. fresh%delimiter, "deallocate: delimiter")
  CALL OK(afile%delimiter .EQ. fileopt%lf, "deallocate: line feed")
END BLOCK

! Test 3: a new Initiate uses the defaults
BLOCK
  CALL afile%Initiate(filename=filename)
  CALL OK(afile%delimiter .EQ. fresh%delimiter, "initiate: delimiter")
  CALL afile%DEALLOCATE()
END BLOCK

END PROGRAM main
