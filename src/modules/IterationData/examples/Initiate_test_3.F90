!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing Initiate method of IterationData class with history
!
! Initiate an IterationData_ with a name and storeHistory = true. The
! history arrays are allocated with bounds 0:maxIter, and the error
! setters store the error of each iteration in them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE IterationData_Class, ONLY: IterationData_
USE IterationData_Class, ONLY: TypeIterationData
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(maxIter=5_I4B, storeHistory=math%yes, name="Newton")

! Test 1: name and storeHistory are stored
BLOCK
  CALL OK(obj%name .EQ. "Newton", "Initiate: name")
  CALL OK(obj%storeHistory, "Initiate: storeHistory")
END BLOCK

! Test 2: the history arrays have bounds 0:maxIter
BLOCK
  CALL OK(ALLOCATED(obj%residualHistory), &
          "Initiate: residualHistory allocated")
  CALL OK(LBOUND(obj%residualHistory, 1) .EQ. 0 .AND. &
          UBOUND(obj%residualHistory, 1) .EQ. 5, &
          "Initiate: residualHistory bounds")
  CALL OK(ALLOCATED(obj%solutionHistory), &
          "Initiate: solutionHistory allocated")
  CALL OK(LBOUND(obj%solutionHistory, 1) .EQ. 0 .AND. &
          UBOUND(obj%solutionHistory, 1) .EQ. 5, &
          "Initiate: solutionHistory bounds")
END BLOCK

! Test 3: the error setters store the history
BLOCK
  CALL obj%SetIterationNumber(2_I4B)
  CALL obj%SetResidualError(0.5_DFP)
  CALL obj%SetSolutionError(0.25_DFP)
  CALL OK(ABS(obj%residualHistory(2) - 0.5_DFP) .LT. tol, &
          "Initiate: residualHistory at iteration 2")
  CALL OK(ABS(obj%solutionHistory(2) - 0.25_DFP) .LT. tol, &
          "Initiate: solutionHistory at iteration 2")
END BLOCK

! Test 4: storeHistory without maxIter uses the default maxIter
BLOCK
  CALL obj%Initiate(storeHistory=math%yes)
  CALL OK(UBOUND(obj%residualHistory, 1) .EQ. TypeIterationData%maxIter, &
          "Initiate: residualHistory bounds with default maxIter")
END BLOCK

! Test 5: without storeHistory there is no history
BLOCK
  CALL obj%Initiate(maxIter=5_I4B)
  CALL OK(.NOT. obj%storeHistory, "Initiate: default storeHistory")
  CALL OK(.NOT. ALLOCATED(obj%residualHistory), &
          "Initiate: no residualHistory")
  CALL OK(.NOT. ALLOCATED(obj%solutionHistory), &
          "Initiate: no solutionHistory")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
