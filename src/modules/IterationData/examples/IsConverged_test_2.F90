!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing IsConverged method of IterationData class (solution)
!
! Check convergence in the solution, and in both the solution and the
! residual.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE IterationData_Class, ONLY: IterationData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IterationData_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: solution, relative test
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%sol, &
                    convergenceType=TypeConvergenceOpt%relative, &
                    solutionRelTolerance=1.0E-2_DFP, &
                    solutionError0=1.0_DFP, solutionError=5.0E-3_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: solution relative, true")

  CALL obj%SetSolutionError(5.0E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: solution relative, false")
END BLOCK

! Test 2: solution, absolute test
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%sol, &
                    convergenceType=TypeConvergenceOpt%absolute, &
                    solutionAbsTolerance=1.0E-4_DFP, &
                    solutionError=5.0E-5_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: solution absolute, true")

  CALL obj%SetSolutionError(5.0E-4_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: solution absolute, false")
END BLOCK

! Test 3: solution, combined test
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%sol, &
                    convergenceType=TypeConvergenceOpt%both, &
                    solutionRelTolerance=1.0E-2_DFP, &
                    solutionAbsTolerance=1.0E-2_DFP, &
                    solutionError0=1.0_DFP, solutionError=1.5E-2_DFP)
  ! bound is 1.0E-2 + 1.0E-2 = 2.0E-2
  CALL OK(obj%IsConverged(), "IsConverged: solution both, true")

  CALL obj%SetSolutionError(2.5E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), "IsConverged: solution both, false")
END BLOCK

! Test 4: residual and solution, absolute test; both must pass
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%both, &
                    convergenceType=TypeConvergenceOpt%absolute, &
                    residualAbsTolerance=1.0E-3_DFP, &
                    solutionAbsTolerance=1.0E-3_DFP, &
                    residualError=1.0E-4_DFP, solutionError=1.0E-4_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: in both, absolute, true")

  CALL obj%SetSolutionError(1.0E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: in both, absolute, solution fails")

  CALL obj%SetSolutionError(1.0E-4_DFP)
  CALL obj%SetResidualError(1.0E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: in both, absolute, residual fails")
END BLOCK

! Test 5: residual and solution, relative test
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%both, &
                    convergenceType=TypeConvergenceOpt%relative, &
                    residualRelTolerance=1.0E-2_DFP, &
                    solutionRelTolerance=1.0E-2_DFP, &
                    residualError0=1.0_DFP, solutionError0=1.0_DFP, &
                    residualError=1.0E-3_DFP, solutionError=1.0E-3_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: in both, relative, true")

  CALL obj%SetResidualError(1.0E-1_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: in both, relative, false")
END BLOCK

! Test 6: residual and solution, combined test
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%both, &
                    convergenceType=TypeConvergenceOpt%both, &
                    residualRelTolerance=1.0E-2_DFP, &
                    residualAbsTolerance=1.0E-2_DFP, &
                    solutionRelTolerance=1.0E-2_DFP, &
                    solutionAbsTolerance=1.0E-2_DFP, &
                    residualError0=1.0_DFP, solutionError0=1.0_DFP, &
                    residualError=1.5E-2_DFP, solutionError=1.5E-2_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: in both, both, true")

  CALL obj%SetSolutionError(2.5E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), "IsConverged: in both, both, false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
