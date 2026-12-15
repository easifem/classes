!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Extract code blocks with empty lines and indented fences
!
! ConvertMarkdownToSource writes every line inside a code block, also
! the empty lines. It does not write the lines with the backticks.
! These lines can have leading spaces. The test writes a markdown
! file with two Fortran blocks, the second one indented.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: mdname = &
  "./ConvertMarkdownToSource_test_2_in.md"
CHARACTER(*), PARAMETER :: outname = &
  "./ConvertMarkdownToSource_test_2_out.F90"
TYPE(TxtFile_) :: mdfile, srcfile

CALL e%SetQuietMode(math%yes)

CALL mdfile%Initiate(filename=mdname, status="REPLACE", action="WRITE")
CALL mdfile%OPEN()
CALL mdfile%WRITE("```fortran")
CALL mdfile%WRITE("PRINT *, 1")
CALL mdfile%WRITE("")
CALL mdfile%WRITE("PRINT *, 2")
CALL mdfile%WRITE("```")
CALL mdfile%WRITE("")
CALL mdfile%WRITE("Some text.")
CALL mdfile%WRITE("")
CALL mdfile%WRITE("  ```fortran")
CALL mdfile%WRITE("  PRINT *, 3")
CALL mdfile%WRITE("  ```")
CALL mdfile%WRITE("More text.")
CALL mdfile%DEALLOCATE()

CALL mdfile%Initiate(filename=mdname, status="OLD", action="READ")
CALL mdfile%OPEN()
CALL srcfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL srcfile%OPEN()

CALL mdfile%ConvertMarkdownToSource(outfile=srcfile)

CALL mdfile%DEALLOCATE(delete=math%yes)
CALL srcfile%DEALLOCATE()

! Test 1: the output holds the code lines and the empty line
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)
  LOGICAL(LGT) :: isok

  CALL srcfile%Initiate(filename=outname, status="OLD", action="READ")
  CALL srcfile%OPEN()
  CALL srcfile%ReadLines(val=lines)
  CALL srcfile%DEALLOCATE(delete=math%yes)

  isok = SIZE(lines) .EQ. 4
  CALL OK(isok, "ConvertMarkdownToSource: 4 lines")

  IF (isok) THEN
    CALL OK(lines(1)%chars() .EQ. "PRINT *, 1", &
            "ConvertMarkdownToSource: no empty line at the start")
    CALL OK(lines(2)%LEN_TRIM() .EQ. 0, &
            "ConvertMarkdownToSource: empty line inside the block")
    CALL OK(lines(3)%chars() .EQ. "PRINT *, 2", &
            "ConvertMarkdownToSource: line after the empty line")
    CALL OK(lines(4)%chars() .EQ. "  PRINT *, 3", &
            "ConvertMarkdownToSource: indented block")
  END IF
END BLOCK

END PROGRAM main
