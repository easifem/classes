!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Parse a small module file with ReadModuleFile
!
! The test writes a small module `Foo_Class` to a text file. The module
! has a docblock, two USE lines, one user type `Foo_` and one interface
! `obj_Run`. It then opens the file and calls ReadModuleFile.
!
! The tests check that:
!
! - the module name and the module dir are read,
! - the used modules are listed in moduleUsed,
! - one user type and one procedure are read, with their names.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadModuleFile_test_1.txt"
CHARACTER(52), PARAMETER :: sample(45) = [CHARACTER(52) :: &
  & "! header comment", &
  & "", &
  & "!> author: Me", &
  & "! date: 2026-12-13", &
  & "! summary: A sample module", &
  & "!", &
  & "!# Sample", &
  & "!", &
  & "! Body text.", &
  & "", &
  & "MODULE Foo_Class", &
  & "USE GlobalData, ONLY: I4B", &
  & "USE String_Class, ONLY: String", &
  & "IMPLICIT NONE", &
  & "PRIVATE", &
  & "", &
  & "!> author: Me", &
  & "! date: 2026-12-13", &
  & "! summary: A sample type", &
  & "", &
  & "TYPE :: Foo_", &
  & "  INTEGER(I4B) :: n = 0", &
  & "  !! number of items", &
  & "  TYPE(String) :: name", &
  & "  !! name of foo", &
  & "CONTAINS", &
  & "  PRIVATE", &
  & "  PROCEDURE, PUBLIC, PASS(obj) :: Run => obj_Run", &
  & "  !! run foo", &
  & "END TYPE Foo_", &
  & "", &
  & "!> author: Me", &
  & "! date: 2026-12-13", &
  & "! summary: Run foo", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE obj_Run(obj, n)", &
  & "    CLASS(Foo_), INTENT(INOUT) :: obj", &
  & "    !! foo object", &
  & "    INTEGER(I4B), INTENT(IN) :: n", &
  & "    !! count", &
  & "  END SUBROUTINE obj_Run", &
  & "END INTERFACE", &
  & "", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: astr
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()

CALL obj%ReadModuleFile()

! Test 1: module name and module dir
BLOCK
  CALL OK(obj%moduleName%chars() .EQ. "Foo_Class", "moduleName")
  CALL OK(obj%moduleDir%chars() .EQ. "Foo", "moduleDir")
END BLOCK

! Test 2: used modules
BLOCK
  CALL OK(INDEX(obj%moduleUsed%chars(), "GlobalData") .GT. 0 .AND. &
          INDEX(obj%moduleUsed%chars(), "String_Class") .GT. 0, &
          "moduleUsed lists GlobalData and String_Class")
END BLOCK

! Test 3: user types
BLOCK
  isok = ALLOCATED(obj%userTypes)
  IF (isok) isok = SIZE(obj%userTypes) .EQ. 1
  CALL OK(isok, "one user type")
  IF (isok) isok = ASSOCIATED(obj%userTypes(1)%ptr)
  IF (isok) THEN
    astr = obj%userTypes(1)%ptr%GetName()
    isok = astr%chars() .EQ. "Foo_"
  END IF
  CALL OK(isok, "user type name is Foo_")
END BLOCK

! Test 4: procedures
BLOCK
  isok = ALLOCATED(obj%procs)
  IF (isok) isok = SIZE(obj%procs) .EQ. 1
  CALL OK(isok, "one procedure")
  IF (isok) isok = ASSOCIATED(obj%procs(1)%ptr)
  IF (isok) THEN
    astr = obj%procs(1)%ptr%GetName()
    isok = astr%chars() .EQ. "obj_Run"
  END IF
  CALL OK(isok, "procedure name is obj_Run")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample module to a text file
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
