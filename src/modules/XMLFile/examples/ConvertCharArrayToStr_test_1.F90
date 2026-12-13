!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Convert an array of characters to a String
!
! ConvertCharArrayToStr joins the characters of chars into one String.
! Blanks are kept.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: ConvertCharArrayToStr
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a short word
BLOCK
  TYPE(String) :: astr
  CALL ConvertCharArrayToStr(chars=["a", "b", "c"], strobj=astr)
  CALL OK(astr == "abc", "ConvertCharArrayToStr: abc")
  CALL OK(astr%LEN() .EQ. 3, "ConvertCharArrayToStr: length")
END BLOCK

! Test 2: blanks inside are kept
BLOCK
  TYPE(String) :: astr
  CALL ConvertCharArrayToStr(chars=["<", "a", " ", "/", ">"], strobj=astr)
  CALL OK(astr == "<a />", "ConvertCharArrayToStr: with a blank")
END BLOCK

! Test 3: an empty array gives an empty String
BLOCK
  TYPE(String) :: astr
  CHARACTER(1) :: empty(0)
  CALL ConvertCharArrayToStr(chars=empty, strobj=astr)
  CALL OK(astr%LEN() .EQ. 0, "ConvertCharArrayToStr: empty array")
END BLOCK

END PROGRAM main
