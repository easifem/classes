!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Extract the Fortran code blocks of a markdown file
!
! ConvertMarkdownToSource reads a markdown file and writes the lines
! inside its fenced code blocks of one language ("fortran" by
! default) to another file. Code blocks of other languages and the
! text outside code blocks are skipped. `TxtFile_data_4.md` has two
! Fortran blocks with three code lines in total and one bash block.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outname = &
  "./ConvertMarkdownToSource_test_1_out.F90"
TYPE(TxtFile_) :: mdfile, srcfile

CALL e%SetQuietMode(math%yes)

CALL mdfile%Initiate(filename="./TxtFile_data_4.md", status="OLD", &
                     action="READ")
CALL mdfile%OPEN()

CALL srcfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL srcfile%OPEN()

CALL mdfile%ConvertMarkdownToSource(outfile=srcfile, lang="fortran")

CALL mdfile%DEALLOCATE()
CALL srcfile%DEALLOCATE()

! Test 1: only the code lines of the Fortran blocks are written
BLOCK
  TYPE(String), ALLOCATABLE :: lines(:)

  CALL srcfile%Initiate(filename=outname, status="OLD", action="READ")
  CALL srcfile%OPEN()
  CALL srcfile%ReadLines(val=lines, ignoreBlank=math%yes)
  CALL srcfile%DEALLOCATE(delete=math%yes)

  CALL OK(SIZE(lines) .EQ. 3, &
          "ConvertMarkdownToSource: 3 code lines")
  CALL OK(lines(1)%chars() .EQ. 'PRINT *, "a"', &
          "ConvertMarkdownToSource: line 1")
  CALL OK(lines(2)%chars() .EQ. 'PRINT *, "b"', &
          "ConvertMarkdownToSource: line 2")
  CALL OK(lines(3)%chars() .EQ. 'PRINT *, "c"', &
          "ConvertMarkdownToSource: line 3 from the second block")
END BLOCK

END PROGRAM main
