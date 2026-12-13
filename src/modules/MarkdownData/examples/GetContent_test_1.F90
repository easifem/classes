!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetContent method of MarkdownData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MarkdownData_) :: obj
TYPE(String) :: ans

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(frontmatter=String("title: TimeOpt"), &
                  content=String("Time options"))

! Test 1: returns the stored content
BLOCK
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "Time options", "GetContent value")
END BLOCK

! Test 2: content and frontmatter are different components
BLOCK
  ans = obj%GetContent()
  CALL OK(ans%chars() .NE. "title: TimeOpt", &
          "GetContent does not return frontmatter")
END BLOCK
END PROGRAM main
