!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AbstractPlot Deallocate is a stub that raises an error

PROGRAM main
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

! A child that keeps the Deallocate of AbstractPlot_
TYPE, EXTENDS(AbstractPlot_) :: MyPlot_
END TYPE MyPlot_

TYPE(MyPlot_) :: obj

CALL e%SetQuietMode(math%yes)
! The stub raises an error; keep the program running to check it.
CALL e%SetStopOnError(math%no)

! Test 1: Deallocate of the base type reports NOT IMPLEMENTED
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(INDEX(e%GetLastMessage(), "NOT IMPLEMENTED") .GT. 0, &
          "Deallocate is not implemented")
END BLOCK

CALL e%SetStopOnError(math%yes)
END PROGRAM main
