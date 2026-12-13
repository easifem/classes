!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write the markdown page of a procedure
!
! GenerateMarkdownDocs writes the file `<name>.md` in the working
! directory. The file has the frontmatter and the content of the
! markdown data, then an `Interface` section with the code of the
! procedure in a fortran code fence.
!
! The test reads a whole interface with ParseLine1 to ParseLine4, sets
! the markdown data, and writes `obj_Foo.md`. It checks that the file
! holds:
!
! - the content of the markdown data,
! - the heading `## Interface`,
! - the code fence and the code of the procedure.
!
! At the end the test deletes `obj_Foo.md`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MarkdownData_Class, ONLY: MarkdownData_
USE ProcedureData_Class, ONLY: ProcedureData_
USE ProcedureData_Class, ONLY: ProcedureEntry_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mdfile = "obj_Foo.md"
TYPE(ProcedureData_) :: proc
TYPE(ProcedureEntry_), TARGET :: arg1
TYPE(MarkdownData_) :: mdData

CALL e%SetQuietMode(math%yes)

CALL mdData%Initiate(frontmatter=String("---"//NEW_LINE("a")// &
                                        "title: obj_Foo"//NEW_LINE("a")// &
                                        "---"), &
                     content=String("Foo does nothing."))

CALL proc%ParseLine1(String("INTERFACE"))
CALL proc%ParseLine2(String("  MODULE SUBROUTINE obj_Foo(obj)"))
CALL proc%SetMd(mdData)
CALL proc%AllocateArgs(1)
CALL arg1%SetName(String("CLASS(Foo_), INTENT(INOUT) :: obj"))
CALL arg1%SetDoc(String("!! the object"))
CALL proc%SetArgPointer(indx=1, val=arg1)
CALL proc%ParseLine3(String("  END SUBROUTINE obj_Foo"))
CALL proc%ParseLine4(String("END INTERFACE"))

CALL proc%GenerateMarkdownDocs()

! Test 1: content
BLOCK
  CALL OK(FileHas("Foo does nothing."), "content")
END BLOCK

! Test 2: Interface heading
BLOCK
  CALL OK(FileHas("## Interface"), "## Interface")
END BLOCK

! Test 3: code fence and code
BLOCK
  CALL OK(FileHas("```fortran"), "code fence")
  CALL OK(FileHas("MODULE SUBROUTINE obj_Foo(obj)"), "code: first line")
  CALL OK(FileHas("CLASS(Foo_), INTENT(INOUT) :: obj"), "code: argument")
  CALL OK(FileHas("END INTERFACE"), "code: last line")
END BLOCK

CALL DeleteFile()

CONTAINS

!> Returns true if a line of mdfile is equal to text
!> (leading and trailing blanks are ignored).

FUNCTION FileHas(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans

  INTEGER(I4B) :: unitNo, ios
  CHARACTER(512) :: line, iomsg

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=mdfile, STATUS="OLD", ACTION="READ", &
        IOSTAT=ios, IOMSG=iomsg)
  IF (ios .NE. 0) RETURN
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (TRIM(ADJUSTL(line)) .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FileHas

!> Deletes mdfile if it exists.

SUBROUTINE DeleteFile()
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(512) :: iomsg

  OPEN (NEWUNIT=unitNo, FILE=mdfile, STATUS="OLD", ACTION="READWRITE", &
        IOSTAT=ios, IOMSG=iomsg)
  IF (ios .EQ. 0) CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE DeleteFile

END PROGRAM main
