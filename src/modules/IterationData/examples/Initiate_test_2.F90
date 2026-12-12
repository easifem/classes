!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate method of IterationData class without arguments
!
! Initiate an IterationData_ without optional arguments. The data that
! is not given keeps the default values of the type, which are stored
! in the parameter TypeIterationData.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE IterationData_Class, ONLY: IterationData_
USE IterationData_Class, ONLY: TypeIterationData
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate()

! Test 1: Initiate sets isInit
BLOCK
  CALL OK(obj%isInit, "Initiate(): isInit is true")
END BLOCK

! Test 2: Initiate keeps the default maxIter
BLOCK
  CALL OK(obj%maxIter .EQ. TypeIterationData%maxIter, &
          "Initiate(): default maxIter")
END BLOCK

! Test 3: Initiate keeps the default convergence options
BLOCK
  CALL OK(obj%convergenceType .EQ. TypeConvergenceOpt%relative, &
          "Initiate(): default convergenceType")
  CALL OK(obj%convergenceIn .EQ. TypeConvergenceOpt%res, &
          "Initiate(): default convergenceIn")
  CALL OK(obj%normType .EQ. TypeConvergenceOpt%normL2, &
          "Initiate(): default normType")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
