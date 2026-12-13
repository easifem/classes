!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing Copy method of MarkdownData class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MarkdownData_Class, ONLY: MarkdownData_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MarkdownData_) :: obj, obj2
TYPE(String) :: ans

CALL e%SetQuietMode(math%yes)

CALL obj2%Initiate(frontmatter=String("title: Copy"), &
                   content=String("copied text"))

! Test 1: copy into an empty object
BLOCK
  CALL obj%Copy(obj2)
  ans = obj%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "title: Copy", "Copy frontmatter")
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "copied text", "Copy content")
END BLOCK

! Test 2: the source is not changed
BLOCK
  ans = obj2%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "title: Copy", "Copy keeps source")
END BLOCK

! Test 3: copy overwrites old data
BLOCK
  CALL obj2%Initiate(frontmatter=String("x: 2"), content=String("new"))
  CALL obj%Copy(obj2)
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "new", "Copy overwrites content")
END BLOCK
END PROGRAM main
