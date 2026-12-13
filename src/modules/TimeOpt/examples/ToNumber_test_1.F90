!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing ToNumber method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE TimeOpt_Class, ONLY: TypeTimeOpt
IMPLICIT NONE

TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: static and steady names
BLOCK
  CALL OK(obj%ToNumber("Static") .EQ. TypeTimeOpt%static, &
          "ToNumber Static")
  CALL OK(obj%ToNumber("STEADY") .EQ. TypeTimeOpt%steady, &
          "ToNumber STEADY")
END BLOCK

! Test 2: pseudostatic name, any case
BLOCK
  CALL OK(obj%ToNumber("pseudostatic") .EQ. TypeTimeOpt%pseudostatic, &
          "ToNumber pseudostatic")
END BLOCK

! Test 3: transient and dynamic names
BLOCK
  CALL OK(obj%ToNumber("Transient") .EQ. TypeTimeOpt%transient, &
          "ToNumber Transient")
  CALL OK(obj%ToNumber("dynamic") .EQ. TypeTimeOpt%dynamic, &
          "ToNumber dynamic")
END BLOCK

! Test 4: ToNumber inverts ToString
BLOCK
  CALL obj%SetParam(timeDependency=TypeTimeOpt%pseudostatic)
  CALL OK(obj%ToNumber(obj%ToString()) .EQ. TypeTimeOpt%pseudostatic, &
          "ToNumber(ToString())")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
