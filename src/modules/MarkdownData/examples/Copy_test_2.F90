!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Copy method of MarkdownData class, when an object is
!          copied into itself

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

CALL obj%Initiate(frontmatter=String("  a: 1  "), &
                  content=String("  some text  "))

! Test 1: copy of an object into itself keeps the data
BLOCK
  CALL obj%Copy(obj)
  ans = obj%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "a: 1", "Self copy keeps frontmatter")
  CALL OK(ans%LEN() .EQ. 4, "Self copy keeps frontmatter length")
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "some text", "Self copy keeps content")
  CALL OK(ans%LEN() .EQ. 9, "Self copy keeps content length")
END BLOCK

! Test 2: the object can still be copied into another object
BLOCK
  CALL obj2%Copy(obj)
  ans = obj2%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "a: 1", "Copy after self copy, frontmatter")
  ans = obj2%GetContent()
  CALL OK(ans%chars() .EQ. "some text", "Copy after self copy, content")
END BLOCK
END PROGRAM main
