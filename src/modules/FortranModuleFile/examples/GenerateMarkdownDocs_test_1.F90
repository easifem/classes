!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write markdown docs with GenerateMarkdownDocs
!
! The test writes a small module `Foo_Class` with one user type `Foo_`
! and one interface `obj_Run`, parses it with ReadModuleFile, and then
! calls GenerateMarkdownDocs. The markdown files are written in the
! directory `Foo`, the module dir; the test deletes them at the end.
!
! The tests check that:
!
! - `_index.md`, `Foo_.md` and `obj_Run.md` are written in `Foo`,
! - `_index.md` has the sections for used modules, user types and
!   procedures,
! - no file is written in the current directory, which does not change.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE System_Method, ONLY: System_Getcwd
USE System_Method, ONLY: System_Rmdir
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "GenerateMarkdownDocs_test_1.txt"
CHARACTER(*), PARAMETER :: docDir = "Foo"
CHARACTER(*), PARAMETER :: indexFile = docDir//"/_index.md"
CHARACTER(*), PARAMETER :: typeFile = docDir//"/Foo_.md"
CHARACTER(*), PARAMETER :: procFile = docDir//"/obj_Run.md"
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
CHARACTER(:), ALLOCATABLE :: dirBefore, dirAfter
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)

! Remove files that an older run can have left in the current directory
CALL DeleteFile("_index.md")
CALL DeleteFile("Foo_.md")
CALL DeleteFile("obj_Run.md")

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
CALL obj%ReadModuleFile()

CALL System_Getcwd(dirBefore, ierr)
CALL obj%GenerateMarkdownDocs()
CALL System_Getcwd(dirAfter, ierr)

! Test 1: the files are written in the module dir
BLOCK
  INQUIRE (file=indexFile, exist=isok)
  CALL OK(isok, "Foo/_index.md is written")
  INQUIRE (file=typeFile, exist=isok)
  CALL OK(isok, "Foo/Foo_.md is written")
  INQUIRE (file=procFile, exist=isok)
  CALL OK(isok, "Foo/obj_Run.md is written")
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

! Test 3: the current directory
BLOCK
  CALL OK(dirBefore .EQ. dirAfter, "current directory does not change")
  CALL CheckNoFile("_index.md")
  CALL CheckNoFile("Foo_.md")
  CALL CheckNoFile("obj_Run.md")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)
CALL DeleteFile(indexFile)
CALL DeleteFile(typeFile)
CALL DeleteFile(procFile)
ierr = System_Rmdir(docDir)

CONTAINS

!----------------------------------------------------------------------------
!                                                                CheckNoFile
!----------------------------------------------------------------------------

! Check that the file is not in the current directory
SUBROUTINE CheckNoFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  LOGICAL(LGT) :: isThere

  INQUIRE (file=filename, exist=isThere)
  CALL OK(.NOT. isThere, "no "//filename//" in the current directory")
END SUBROUTINE CheckNoFile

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
