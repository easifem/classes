!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate an XMLTag whose name starts with xml
!
! XML reserves the names that start with "xml". Initiate raises one
! error for such a name, and the message tells the reason. The test
! turns off stop-on-error, so the program goes on.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE XMLTag_Class, ONLY: EMPTY_ELEMENT_TAG
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a name in lower case
CALL CheckName("<xmlfoo/>", "xmlfoo")

! Test 2: a name in mixed case
CALL CheckName("<XmLfoo/>", "XmLfoo")

CALL e%SetStopOnError(math%yes)

CONTAINS

! Initiates a tag from text and checks the error
SUBROUTINE CheckName(text, label)
  CHARACTER(LEN=*), INTENT(IN) :: text
    !! text of one empty element
  CHARACTER(LEN=*), INTENT(IN) :: label
    !! name used in the test messages
  TYPE(XMLTag_), TARGET :: obj
  CHARACTER(1) :: cache(LEN(text))
  INTEGER(I4B) :: iTag(3, 1), ii, nerr

  DO ii = 1, LEN(text)
    cache(ii) = text(ii:ii)
  END DO
  iTag(:, 1) = [1_I4B, LEN(text, KIND=I4B), EMPTY_ELEMENT_TAG]

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(cachedFile=cache, iTag=iTag, lines=[LEN(text)], &
                    tagStart=1, tagEnd=1)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Initiate ("//label//"): one error")
  CALL OK(INDEX(e%GetLastMessage(), "cannot start with XML") .GT. 0, &
          "Initiate ("//label//"): the message tells the reason")
  CALL OK(obj%name == "", "Initiate ("//label//"): name is empty")
  CALL obj%DEALLOCATE()
END SUBROUTINE CheckName

END PROGRAM main
