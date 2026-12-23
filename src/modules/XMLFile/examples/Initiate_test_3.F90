!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate an XMLTag whose name starts with xml
!
! XML reserves the names that start with "xml". Initiate raises one
! error for such a name, and the message tells the reason. The test
! turns off stop-on-error, so the program goes on.
!
! The messages go to a scratch file, because in a debug build the [END]
! message of Initiate replaces the error in GetLastMessage.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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
  CHARACTER(512) :: line, msg
  INTEGER(I4B) :: iTag(3, 1), ii, nerr, logUnit, ios
  LOGICAL(LGT) :: found

  DO ii = 1, LEN(text)
    cache(ii) = text(ii:ii)
  END DO
  iTag(:, 1) = [1_I4B, LEN(text, KIND=I4B), EMPTY_ELEMENT_TAG]

  OPEN (NEWUNIT=logUnit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL e%SetLogFileUnit(logUnit)
  CALL e%SetLogActive(math%yes)

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(cachedFile=cache, iTag=iTag, tagStart=1, &
                    tagEnd=1)
  CALL e%SetLogActive(math%no)

  found = math%no
  REWIND (logUnit)
  readLoop: DO
    READ (logUnit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "[ERROR]") .GT. 0 .AND. &
        INDEX(line, "cannot start with XML") .GT. 0) found = math%yes
  END DO readLoop
  CLOSE (logUnit)

  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Initiate ("//label//"): one error")
  CALL OK(found, "Initiate ("//label//"): the message tells the reason")
  CALL OK(obj%name == "", "Initiate ("//label//"): name is empty")
  CALL obj%DEALLOCATE()
END SUBROUTINE CheckName

END PROGRAM main
