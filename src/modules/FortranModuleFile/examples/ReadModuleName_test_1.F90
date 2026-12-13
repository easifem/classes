!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the module name with ReadModuleName
!
! The test writes a short module file: a docblock, a blank line, the
! MODULE statement and the END MODULE statement.
!
! The tests check that:
!
! - the name after MODULE is stored in moduleName,
! - a second call finds no MODULE statement (END MODULE does not count)
!   and leaves moduleName unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadModuleName_test_1.txt"
CHARACTER(24), PARAMETER :: sample(5) = [CHARACTER(24) :: &
  & "!> author: Me", &
  & "! summary: s", &
  & "", &
  & "MODULE Foo_Class", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: read the module name
BLOCK
  CALL obj%ReadModuleName(lineLoc=lineLoc, numLineRead=numLineRead, &
                          isFound=isFound)
  CALL OK(isFound, "MODULE statement found")
  CALL OK(obj%moduleName%chars() .EQ. "Foo_Class", "moduleName")
  CALL OK(lineLoc .EQ. 4, "lineLoc at the MODULE statement")
END BLOCK

! Test 2: no second MODULE statement
BLOCK
  CALL obj%ReadModuleName(lineLoc=lineLoc, numLineRead=numLineRead, &
                          isFound=isFound)
  CALL OK(.NOT. isFound, "END MODULE is not a MODULE statement")
  CALL OK(obj%moduleName%chars() .EQ. "Foo_Class", &
          "moduleName is unchanged")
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
