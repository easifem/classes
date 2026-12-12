!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Check if a line is a valid record
!
! IsValidRecord returns true for a line with data. A blank line is
! valid unless ignoreBlank is true. A comment line (first non-blank
! character is the comment symbol, "#" by default) is valid unless
! ignoreComment is true. The file does not need to be open.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj
TYPE(String) :: dataLine, blankLine, hashLine, bangLine

CALL e%SetQuietMode(math%yes)

dataLine = "1 2 3"
blankLine = "   "
hashLine = "  # a comment"
bangLine = "! a comment"

! Test 1: a data line is always valid
BLOCK
  CALL OK(obj%IsValidRecord(aline=dataLine), &
          "IsValidRecord: data line, default options")
  CALL OK(obj%IsValidRecord(aline=dataLine, ignoreComment=math%yes, &
                            ignoreBlank=math%yes), &
          "IsValidRecord: data line, ignore comment and blank")
END BLOCK

! Test 2: a blank line is valid unless ignoreBlank is true
BLOCK
  CALL OK(obj%IsValidRecord(aline=blankLine), &
          "IsValidRecord: blank line, default options")
  CALL OK(.NOT. obj%IsValidRecord(aline=blankLine, ignoreBlank=math%yes), &
          "IsValidRecord: blank line, ignoreBlank")
END BLOCK

! Test 3: a comment line is valid unless ignoreComment is true
BLOCK
  CALL OK(obj%IsValidRecord(aline=hashLine), &
          "IsValidRecord: comment line, default options")
  CALL OK(.NOT. obj%IsValidRecord(aline=hashLine, &
                                  ignoreComment=math%yes), &
          "IsValidRecord: comment line with leading blanks, ignoreComment")
END BLOCK

! Test 4: commentSymbol changes the comment symbol
BLOCK
  CALL OK(obj%IsValidRecord(aline=bangLine, ignoreComment=math%yes), &
          "IsValidRecord: '!' is data with the default symbol")
  CALL OK(.NOT. obj%IsValidRecord(aline=bangLine, &
                                  ignoreComment=math%yes, &
                                  commentSymbol="!"), &
          "IsValidRecord: '!' is a comment with commentSymbol='!'")
END BLOCK

END PROGRAM main
