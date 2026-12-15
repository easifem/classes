!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ReadModuleName skips module procedures
!
! The test writes a text file in which MODULE SUBROUTINE, MODULE FUNCTION
! and MODULE PROCEDURE statements are before and after the MODULE
! statement. A comment follows the module name.
!
! The tests check that:
!
! - the statements before the MODULE statement are skipped, and the
!   lines read are counted,
! - the module name does not contain the comment,
! - the statements after the MODULE statement are not a module, and
!   moduleName is unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadModuleName_test_2.txt"
CHARACTER(40), PARAMETER :: sample(8) = [CHARACTER(40) :: &
  & "MODULE SUBROUTINE obj_Run(obj)", &
  & "MODULE PURE FUNCTION obj_Get(obj)", &
  & "MODULE PROCEDURE obj_Set", &
  & "", &
  & "MODULE   Foo_Class ! the class", &
  & "MODULE SUBROUTINE obj_Stop(obj)", &
  & "MODULE PROCEDURE obj_Set", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj
INTEGER(I4B) :: lineLoc, numLineRead
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: skip the module procedures before the MODULE statement
BLOCK
  CALL obj%ReadModuleName(lineLoc=lineLoc, numLineRead=numLineRead, &
                          isFound=isFound)
  CALL OK(isFound, "MODULE statement found")
  CALL OK(obj%moduleName%chars() .EQ. "Foo_Class", "moduleName")
  CALL OK(lineLoc .EQ. 5, "lineLoc at the MODULE statement")
  CALL OK(numLineRead .EQ. 5, "numLineRead counts the skipped lines")
END BLOCK

! Test 2: module procedures after the MODULE statement are not a module
BLOCK
  CALL obj%ReadModuleName(lineLoc=lineLoc, numLineRead=numLineRead, &
                          isFound=isFound)
  CALL OK(.NOT. isFound, "module procedures are not a module")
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
