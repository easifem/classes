!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondSAINV method of LinSolverOpt class
!
! SetPrecondSAINV sets the drop criterion of the SAINV preconditioner.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set drop
BLOCK
  CALL obj%SetPrecondSAINV(p_sainv_drop=0.3_DFP)
  CALL OK(ABS(obj%GetSainvDrop() - 0.3_DFP) .LT. tol, &
          "SetPrecondSAINV drop")
END BLOCK

! Test 2: no argument, drop unchanged
BLOCK
  CALL obj%SetPrecondSAINV()
  CALL OK(ABS(obj%GetSainvDrop() - 0.3_DFP) .LT. tol, &
          "SetPrecondSAINV without argument")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
