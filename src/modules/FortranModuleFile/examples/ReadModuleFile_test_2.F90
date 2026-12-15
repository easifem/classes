!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Call ReadModuleFile several times on the same object
!
! The test writes a small module with two USE lines, one user type and
! one interface. It reads the file three times: once, again after
! Rewind, and again without Rewind.
!
! The tests check that each read gives the same result: the module
! name, the used modules, one user type and one procedure.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "ReadModuleFile_test_2.txt"
CHARACTER(50), PARAMETER :: sample(22) = [CHARACTER(50) :: &
  & "!> author: Me", &
  & "! summary: A sample module", &
  & "", &
  & "MODULE Foo_Class", &
  & "USE GlobalData, ONLY: I4B", &
  & "USE String_Class, ONLY: String", &
  & "IMPLICIT NONE", &
  & "", &
  & "TYPE :: Foo_", &
  & "  INTEGER(I4B) :: n = 0", &
  & "  !! number of items", &
  & "CONTAINS", &
  & "  PROCEDURE, PUBLIC, PASS(obj) :: Run => obj_Run", &
  & "  !! run foo", &
  & "END TYPE Foo_", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE obj_Run(obj)", &
  & "    CLASS(Foo_), INTENT(INOUT) :: obj", &
  & "  END SUBROUTINE obj_Run", &
  & "END INTERFACE", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()

! Test 1: first read
BLOCK
  CALL obj%ReadModuleFile()
  CALL CheckData("first read")
END BLOCK

! Test 2: read again after Rewind
BLOCK
  CALL obj%REWIND()
  CALL obj%ReadModuleFile()
  CALL CheckData("second read, after Rewind")
END BLOCK

! Test 3: read again, ReadModuleFile rewinds the file itself
BLOCK
  CALL obj%ReadModuleFile()
  CALL CheckData("third read, without Rewind")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                  CheckData
!----------------------------------------------------------------------------

! Check the data parsed from the sample module
SUBROUTINE CheckData(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(String) :: astr
  LOGICAL(LGT) :: isok

  CALL OK(obj%moduleName%chars() .EQ. "Foo_Class", msg//": moduleName")
  CALL OK(obj%moduleUsed%chars() .EQ. &
          "GlobalData"//CHAR_LF//"String_Class", msg//": moduleUsed")

  isok = ALLOCATED(obj%userTypes)
  IF (isok) isok = SIZE(obj%userTypes) .EQ. 1
  IF (isok) isok = ASSOCIATED(obj%userTypes(1)%ptr)
  IF (isok) THEN
    astr = obj%userTypes(1)%ptr%GetName()
    isok = astr%chars() .EQ. "Foo_"
  END IF
  CALL OK(isok, msg//": one user type, Foo_")

  isok = ALLOCATED(obj%procs)
  IF (isok) isok = SIZE(obj%procs) .EQ. 1
  IF (isok) isok = ASSOCIATED(obj%procs(1)%ptr)
  IF (isok) THEN
    astr = obj%procs(1)%ptr%GetName()
    isok = astr%chars() .EQ. "obj_Run"
  END IF
  CALL OK(isok, msg//": one procedure, obj_Run")
END SUBROUTINE CheckData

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
