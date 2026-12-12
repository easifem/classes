!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate method of IterationData class
!
! Initiate an IterationData_ with every optional argument and check that
! each value is stored.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  maxIter=50_I4B, iterationNumber=3_I4B, &
  residualError0=10.0_DFP, residualError=2.0_DFP, &
  residualRelTolerance=1.0E-6_DFP, residualAbsTolerance=1.0E-7_DFP, &
  solutionError0=5.0_DFP, solutionError=1.0_DFP, &
  solutionRelTolerance=1.0E-4_DFP, solutionAbsTolerance=1.0E-3_DFP, &
  convergenceType=TypeConvergenceOpt%absolute, &
  convergenceIn=TypeConvergenceOpt%sol, &
  normType=TypeConvergenceOpt%normInfinity, &
  converged=math%yes, timeAtStart=0.5_DFP, timeAtEnd=1.5_DFP)

! Test 1: integer data
BLOCK
  CALL OK(obj%isInit, "Initiate: isInit is true")
  CALL OK(obj%maxIter .EQ. 50, "Initiate: maxIter")
  CALL OK(obj%iterationNumber .EQ. 3, "Initiate: iterationNumber")
  CALL OK(obj%convergenceType .EQ. TypeConvergenceOpt%absolute, &
          "Initiate: convergenceType")
  CALL OK(obj%convergenceIn .EQ. TypeConvergenceOpt%sol, &
          "Initiate: convergenceIn")
  CALL OK(obj%normType .EQ. TypeConvergenceOpt%normInfinity, &
          "Initiate: normType")
  CALL OK(obj%converged, "Initiate: converged")
END BLOCK

! Test 2: residual data
BLOCK
  CALL OK(ABS(obj%residualError0 - 10.0_DFP) .LT. tol, &
          "Initiate: residualError0")
  CALL OK(ABS(obj%residualError - 2.0_DFP) .LT. tol, &
          "Initiate: residualError")
  CALL OK(ABS(obj%residualRelTolerance - 1.0E-6_DFP) .LT. tol, &
          "Initiate: residualRelTolerance")
  CALL OK(ABS(obj%residualAbsTolerance - 1.0E-7_DFP) .LT. tol, &
          "Initiate: residualAbsTolerance")
END BLOCK

! Test 3: solution data
BLOCK
  CALL OK(ABS(obj%solutionError0 - 5.0_DFP) .LT. tol, &
          "Initiate: solutionError0")
  CALL OK(ABS(obj%solutionError - 1.0_DFP) .LT. tol, &
          "Initiate: solutionError")
  CALL OK(ABS(obj%solutionRelTolerance - 1.0E-4_DFP) .LT. tol, &
          "Initiate: solutionRelTolerance")
  CALL OK(ABS(obj%solutionAbsTolerance - 1.0E-3_DFP) .LT. tol, &
          "Initiate: solutionAbsTolerance")
END BLOCK

! Test 4: time data
BLOCK
  CALL OK(ABS(obj%timeAtStart - 0.5_DFP) .LT. tol, &
          "Initiate: timeAtStart")
  CALL OK(ABS(obj%timeAtEnd - 1.5_DFP) .LT. tol, &
          "Initiate: timeAtEnd")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
