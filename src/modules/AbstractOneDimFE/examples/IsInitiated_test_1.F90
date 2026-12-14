!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: IsInitiated before Initiate, after Initiate and after Deallocate

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimHierarchicalFE_Class, ONLY: OneDimHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimHierarchicalFE_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: false before Initiate
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "false before Initiate")
END BLOCK

! Test 2: true after Initiate
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                    order=1_I4B)
  CALL OK(obj%IsInitiated(), "true after Initiate")
END BLOCK

! Test 3: false after Deallocate
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "false after Deallocate")
END BLOCK

END PROGRAM main
