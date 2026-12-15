!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate an XMLTag with blanks around its content
!
! Initiate removes the blanks, tabs and line endings before and after
! the content of an element. It keeps those inside the content.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: CHAR_CR
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: CHAR_TAB
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: END_TAG
USE XMLTag_Class, ONLY: START_TAG
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: content on its own line, as Export writes it
CALL CheckContent(CHAR_LF//"  hi"//CHAR_LF, "hi", "own line")

! Test 2: tabs and carriage returns
CALL CheckContent(CHAR_CR//CHAR_LF//CHAR_TAB//"hi "//CHAR_TAB// &
                  CHAR_CR//CHAR_LF, "hi", "tab and CR")

! Test 3: blanks and line endings inside the content stay
CALL CheckContent(" 1 2"//CHAR_LF//"  3 4 ", "1 2"//CHAR_LF//"  3 4", &
                  "inner blanks")

! Test 4: one character without blanks
CALL CheckContent("x", "x", "one character")

! Test 5: only blanks, and nothing at all
CALL CheckContent(CHAR_LF//"  "//CHAR_LF, "", "only blanks")
CALL CheckContent("", "", "no content")

CONTAINS

! Initiates <a>content</a> and checks the stored content
SUBROUTINE CheckContent(content, expected, label)
  CHARACTER(LEN=*), INTENT(IN) :: content
    !! text between the start tag and the end tag
  CHARACTER(LEN=*), INTENT(IN) :: expected
    !! content that the tag must store
  CHARACTER(LEN=*), INTENT(IN) :: label
    !! name used in the test messages
  CHARACTER(LEN=LEN(content) + 7) :: text
  CHARACTER(1) :: cache(LEN(content) + 7)
  TYPE(XMLTag_), TARGET :: obj
  INTEGER(I4B) :: iTag(3, 2), ii, n

  text = "<a>"//content//"</a>"
  n = LEN(text)
  DO ii = 1, n
    cache(ii) = text(ii:ii)
  END DO
  iTag(:, 1) = [1_I4B, 3_I4B, START_TAG]
  iTag(:, 2) = [n - 3_I4B, n, END_TAG]

  CALL obj%Initiate(cachedFile=cache, iTag=iTag, tagStart=1, tagEnd=2)
  CALL OK(obj%content == expected, "Initiate ("//label//"): content")
  CALL OK(obj%content%LEN() .EQ. LEN(expected), &
          "Initiate ("//label//"): length of content")
  CALL obj%DEALLOCATE()
END SUBROUTINE CheckContent

END PROGRAM main
