!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write markdown docs with GenerateMarkdownDocs
!
! The test writes a small module `Foo_Class` with one user type `Foo_`
! and one interface `obj_Run`, parses it with ReadModuleFile, and then
! calls GenerateMarkdownDocs. The markdown files are written in the
! current directory; the test deletes them at the end.
!
! The tests check that:
!
! - `_index.md`, `Foo_.md` and `obj_Run.md` are written,
! - `_index.md` has the sections for used modules, user types and
!   procedures.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "GenerateMarkdownDocs_test_1.txt"
CHARACTER(*), PARAMETER :: indexFile = "_index.md"
CHARACTER(*), PARAMETER :: typeFile = "Foo_.md"
CHARACTER(*), PARAMETER :: procFile = "obj_Run.md"
CHARACTER(52), PARAMETER :: sample(33) = [CHARACTER(52) :: &
  & "!> author: Me", &
  & "! date: 2026-12-13", &
  & "! summary: A sample module", &
  & "!", &
  & "! Body text.", &
  & "", &
  & "MODULE Foo_Class", &
  & "USE GlobalData, ONLY: I4B", &
  & "IMPLICIT NONE", &
  & "PRIVATE", &
  & "", &
  & "!> author: Me", &
  & "! summary: A sample type", &
  & "", &
  & "TYPE :: Foo_", &
  & "  INTEGER(I4B) :: n = 0", &
  & "  !! number of items", &
  & "CONTAINS", &
  & "  PROCEDURE, PUBLIC, PASS(obj) :: Run => obj_Run", &
  & "  !! run foo", &
  & "END TYPE Foo_", &
  & "", &
  & "!> author: Me", &
  & "! summary: Run foo", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE obj_Run(obj)", &
  & "    CLASS(Foo_), INTENT(INOUT) :: obj", &
  & "    !! foo object", &
  & "  END SUBROUTINE obj_Run", &
  & "END INTERFACE", &
  & "", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
CALL obj%ReadModuleFile()

CALL obj%GenerateMarkdownDocs()

! Test 1: the files are written
BLOCK
  INQUIRE (file=indexFile, exist=isok)
  CALL OK(isok, "_index.md is written")
  INQUIRE (file=typeFile, exist=isok)
  CALL OK(isok, "Foo_.md is written")
  INQUIRE (file=procFile, exist=isok)
  CALL OK(isok, "obj_Run.md is written")
END BLOCK

! Test 2: the sections of _index.md
BLOCK
  CALL OK(CountLines(indexFile, "Used modules") .EQ. 1, &
          "_index.md has the used modules section")
  CALL OK(CountLines(indexFile, "User types") .EQ. 1, &
          "_index.md has the user types section")
  CALL OK(CountLines(indexFile, "Procedures") .EQ. 1, &
          "_index.md has the procedures section")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)
CALL DeleteFile(indexFile)
CALL DeleteFile(typeFile)
CALL DeleteFile(procFile)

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

!----------------------------------------------------------------------------
!                                                                 CountLines
!----------------------------------------------------------------------------

! Number of lines of the file that contain substr, 0 if it cannot open
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=filename, status="old", action="read", &
        iostat=iostat, iomsg=iomsg)
  IF (iostat .NE. 0) RETURN
  readLines: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO readLines
  CLOSE (iunit)
END FUNCTION CountLines

!----------------------------------------------------------------------------
!                                                                 DeleteFile
!----------------------------------------------------------------------------

! Delete a file if it exists
SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, iostat
  LOGICAL(LGT) :: isThere
  CHARACTER(256) :: iomsg

  INQUIRE (file=filename, exist=isThere)
  IF (.NOT. isThere) RETURN
  OPEN (newunit=iunit, file=filename, status="old", action="readwrite", &
        iostat=iostat, iomsg=iomsg)
  IF (iostat .EQ. 0) CLOSE (iunit, status="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
