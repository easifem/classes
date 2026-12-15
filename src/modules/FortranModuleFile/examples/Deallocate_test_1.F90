!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Free the parsed data of a module file with Deallocate
!
! The test writes a small module with one user type and one interface.
! It reads the file, deallocates the object and uses it again.
!
! The tests check that:
!
! - Deallocate frees the user types and the procedures,
! - Deallocate empties the strings and closes the file,
! - a second Deallocate does nothing,
! - the object can be initiated and read again,
! - an object that goes out of scope leaves the file on disk.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Deallocate_test_1.txt"
CHARACTER(50), PARAMETER :: sample(18) = [CHARACTER(50) :: &
  & "!> author: Me", &
  & "! summary: A sample module", &
  & "", &
  & "MODULE Foo_Class", &
  & "USE GlobalData, ONLY: I4B", &
  & "IMPLICIT NONE", &
  & "", &
  & "TYPE :: Foo_", &
  & "  INTEGER(I4B) :: n = 0", &
  & "  !! number of items", &
  & "END TYPE Foo_", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE obj_Run(obj)", &
  & "    CLASS(Foo_), INTENT(INOUT) :: obj", &
  & "  END SUBROUTINE obj_Run", &
  & "END INTERFACE", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: astr
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
CALL obj%ReadModuleFile()

! Test 1: the lists are freed
BLOCK
  isok = HasOneOfEach()
  CALL OK(isok, "one user type and one procedure after the read")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ALLOCATED(obj%userTypes), "userTypes is freed")
  CALL OK(.NOT. ALLOCATED(obj%procs), "procs is freed")
END BLOCK

! Test 2: the strings are empty and the file is closed
BLOCK
  CALL OK(obj%moduleName%LEN_TRIM() .EQ. 0, "moduleName is empty")
  CALL OK(obj%moduleDir%LEN_TRIM() .EQ. 0, "moduleDir is empty")
  CALL OK(obj%moduleUsed%LEN_TRIM() .EQ. 0, "moduleUsed is empty")
  astr = obj%md%GetFrontmatter()
  CALL OK(astr%LEN_TRIM() .EQ. 0, "md is empty")
  CALL OK(.NOT. obj%IsOpen(), "file is closed")
END BLOCK

! Test 3: a second Deallocate does nothing
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. ALLOCATED(obj%userTypes), "second Deallocate")
END BLOCK

! Test 4: the object can be used again
BLOCK
  CALL obj%Initiate(filename=fname, status="OLD")
  CALL obj%OPEN()
  CALL obj%ReadModuleFile()
  isok = HasOneOfEach()
  CALL OK(isok, "read again after Deallocate")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: the object goes out of scope without Deallocate
BLOCK
  CALL ReadInSubroutine(fname)
  INQUIRE (file=fname, exist=isok)
  CALL OK(isok, "file is kept when the object goes out of scope")
END BLOCK

! Remove the file
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                               HasOneOfEach
!----------------------------------------------------------------------------

! Returns .TRUE. if obj holds one user type and one procedure
FUNCTION HasOneOfEach() RESULT(ans)
  LOGICAL(LGT) :: ans

  ans = ALLOCATED(obj%userTypes) .AND. ALLOCATED(obj%procs)
  IF (ans) ans = SIZE(obj%userTypes) .EQ. 1
  IF (ans) ans = SIZE(obj%procs) .EQ. 1
END FUNCTION HasOneOfEach

!----------------------------------------------------------------------------
!                                                           ReadInSubroutine
!----------------------------------------------------------------------------

! Read the file with a local object, which is finalized on return
SUBROUTINE ReadInSubroutine(filename)
  CHARACTER(*), INTENT(IN) :: filename
  TYPE(FortranModuleFile_) :: localObj

  CALL localObj%Initiate(filename=filename, status="OLD")
  CALL localObj%OPEN()
  CALL localObj%ReadModuleFile()
END SUBROUTINE ReadInSubroutine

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
