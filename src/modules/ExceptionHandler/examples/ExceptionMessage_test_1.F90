!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Format an exception message
!
! ExceptionMessage splits a message "module::method - text" into its
! parts and builds a tagged line. It prints the line unless isQuiet
! is true, writes it to logUnit if isLogActive is true, and returns
! the line, followed by " - " and the input, in mesg.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_MAX_MESG_LENGTH
  USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
  USE ExceptionHandler_Class, ONLY: ExceptionMessage
  USE GlobalData, ONLY: LGT
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(EXCEPTION_MAX_MESG_LENGTH) :: mesg
  LOGICAL(LGT) :: isQuiet

  CALL e%SetQuietMode(math%yes)

  isQuiet = math%yes
  mesg = "MyModule.F90::MyMethod() - mesh is empty"
  CALL ExceptionMessage(eCode=EXCEPTION_WARNING, isQuiet=isQuiet, &
                        isLogActive=math%no, logUnit=0, mesg=mesg)

  ! Test 1: type tag
  BLOCK
    CALL OK(INDEX(mesg, "[WARNING]") .GT. 0, "ExceptionMessage: tag")
  END BLOCK

  ! Test 2: module, method and text
  BLOCK
    CALL OK(INDEX(mesg, "[Module] MyModule.F90") .GT. 0, &
            "ExceptionMessage: module")
    CALL OK(INDEX(mesg, "[Method] MyMethod()") .GT. 0, &
            "ExceptionMessage: method")
    CALL OK(INDEX(mesg, "[Message]  mesh is empty") .GT. 0, &
            "ExceptionMessage: text")
  END BLOCK

  ! Test 3: isQuiet is unchanged for a warning
  BLOCK
    CALL OK(isQuiet, "ExceptionMessage: isQuiet unchanged")
  END BLOCK

END PROGRAM main
