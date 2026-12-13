!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: IsInitiated reports the isInit flag of the object

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(AbstractStfemAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object is not initiated")
END BLOCK

! Test 2: AllocateData does not mark the object as initiated
BLOCK
  CALL obj%AllocateData(nnt=2)
  CALL OK(.NOT. obj%IsInitiated(), "AllocateData keeps isInit false")
END BLOCK

! Test 3: IsInitiated returns the isInit flag
BLOCK
  obj%isInit = math%yes
  CALL OK(obj%IsInitiated(), "IsInitiated is true when isInit is set")
END BLOCK

! Test 4: Deallocate resets the flag
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate resets isInit")
END BLOCK

END PROGRAM main
