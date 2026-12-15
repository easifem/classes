!> author: Shion Shimizu
! date: 2026-11-25
! summary: Only the first two given elastic constants are used
!
! With E, K and G given, E and K are used and G is not.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: E, K and G given
BLOCK
  TYPE(LinearElasticModel_) :: obj
  LOGICAL(LGT) :: isGiven(5)

  isGiven = [.TRUE., .FALSE., .TRUE., .TRUE., .FALSE.]
  CALL OK(obj%IsInputUsed(1, isGiven), "IsInputUsed: E is used")
  CALL OK(.NOT. obj%IsInputUsed(2, isGiven), "IsInputUsed: nu not given")
  CALL OK(obj%IsInputUsed(3, isGiven), "IsInputUsed: K is used")
  CALL OK(.NOT. obj%IsInputUsed(4, isGiven), "IsInputUsed: G is third")
  CALL OK(.NOT. obj%IsInputUsed(6, isGiven), "IsInputUsed: out of range")
END BLOCK
END PROGRAM main
