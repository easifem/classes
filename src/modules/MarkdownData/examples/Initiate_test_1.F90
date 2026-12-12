!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing Initiate method of MarkdownData class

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

! Test 1: frontmatter and content are stored
BLOCK
  CALL obj%Initiate(frontmatter=String("title: Mesh"), &
                    content=String("# Mesh"))
  ans = obj%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "title: Mesh", "Initiate frontmatter")
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "# Mesh", "Initiate content")
END BLOCK

! Test 2: leading and trailing blanks are removed
BLOCK
  CALL obj%Initiate(frontmatter=String("   title: Field   "), &
                    content=String("  body text  "))
  ans = obj%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "title: Field", "Initiate trims frontmatter")
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "body text", "Initiate trims content")
END BLOCK

! Test 3: a second call replaces the old data
BLOCK
  CALL obj%Initiate(frontmatter=String("a: 1"), content=String("b"))
  ans = obj%GetFrontmatter()
  CALL OK(ans%chars() .EQ. "a: 1", "Initiate replaces frontmatter")
  ans = obj%GetContent()
  CALL OK(ans%chars() .EQ. "b", "Initiate replaces content")
END BLOCK

! Test 4: empty strings
BLOCK
  CALL obj%Initiate(frontmatter=String(""), content=String(""))
  ans = obj%GetFrontmatter()
  CALL OK(ans%len_trim() .EQ. 0, "Initiate empty frontmatter")
  ans = obj%GetContent()
  CALL OK(ans%len_trim() .EQ. 0, "Initiate empty content")
END BLOCK
END PROGRAM main
