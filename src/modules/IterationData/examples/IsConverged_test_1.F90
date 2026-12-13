!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing IsConverged method of IterationData class (residual)
!
! Check convergence in the residual with the relative, absolute and
! combined tests.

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

! Test 1: relative test, residualError <= relTol * residualError0
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%res, &
                    convergenceType=TypeConvergenceOpt%relative, &
                    residualRelTolerance=1.0E-3_DFP, &
                    residualError0=10.0_DFP, residualError=5.0E-3_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: residual relative, true")

  CALL obj%SetResidualError(5.0E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: residual relative, false")
END BLOCK

! Test 2: absolute test, residualError <= absTol
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%res, &
                    convergenceType=TypeConvergenceOpt%absolute, &
                    residualAbsTolerance=1.0E-3_DFP, &
                    residualError0=10.0_DFP, residualError=5.0E-4_DFP)
  CALL OK(obj%IsConverged(), "IsConverged: residual absolute, true")

  CALL obj%SetResidualError(5.0E-3_DFP)
  CALL OK(.NOT. obj%IsConverged(), &
          "IsConverged: residual absolute, false")
END BLOCK

! Test 3: combined test, residualError <= relTol * err0 + absTol
BLOCK
  CALL obj%Initiate(convergenceIn=TypeConvergenceOpt%res, &
                    convergenceType=TypeConvergenceOpt%both, &
                    residualRelTolerance=1.0E-3_DFP, &
                    residualAbsTolerance=1.0E-2_DFP, &
                    residualError0=10.0_DFP, residualError=1.5E-2_DFP)
  ! bound is 1.0E-2 + 1.0E-2 = 2.0E-2
  CALL OK(obj%IsConverged(), "IsConverged: residual both, true")

  CALL obj%SetResidualError(2.5E-2_DFP)
  CALL OK(.NOT. obj%IsConverged(), "IsConverged: residual both, false")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
