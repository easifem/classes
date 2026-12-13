!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing ToString method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE TimeOpt_Class, ONLY: TypeTimeOpt
IMPLICIT NONE

TYPE(TimeOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: default time dependency is TRANSIENT
BLOCK
  CALL OK(obj%ToString() .EQ. "TRANSIENT", "ToString default")
END BLOCK

! Test 2: static and steady both give STATIC
BLOCK
  CALL obj%SetParam(timeDependency=TypeTimeOpt%static)
  CALL OK(obj%ToString() .EQ. "STATIC", "ToString static")
  CALL obj%SetParam(timeDependency=TypeTimeOpt%steady)
  CALL OK(obj%ToString() .EQ. "STATIC", "ToString steady")
END BLOCK

! Test 3: pseudostatic
BLOCK
  CALL obj%SetParam(timeDependency=TypeTimeOpt%pseudostatic)
  CALL OK(obj%ToString() .EQ. "PSEUDOSTATIC", "ToString pseudostatic")
END BLOCK

! Test 4: transient and dynamic both give TRANSIENT
BLOCK
  CALL obj%SetParam(timeDependency=TypeTimeOpt%dynamic)
  CALL OK(obj%ToString() .EQ. "TRANSIENT", "ToString dynamic")
  CALL obj%SetParam(timeDependency=TypeTimeOpt%transient)
  CALL OK(obj%ToString() .EQ. "TRANSIENT", "ToString transient")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
