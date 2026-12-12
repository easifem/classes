!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondSSOR method of LinSolverOpt class
!
! SetPrecondSSOR sets omega of the SSOR preconditioner.
! It does not change sor_omega of the SOR solver.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set omega
BLOCK
  CALL obj%SetPrecondSSOR(p_ssor_omega=0.6_DFP)
  CALL OK(ABS(obj%GetSsorOmega() - 0.6_DFP) .LT. tol, &
          "SetPrecondSSOR omega")
  CALL OK(obj%GetSorOmega() .EQ. TypeLinSolverOpt%sor_omega, &
          "SetPrecondSSOR keeps sor_omega")
END BLOCK

! Test 2: no argument, omega unchanged
BLOCK
  CALL obj%SetPrecondSSOR()
  CALL OK(ABS(obj%GetSsorOmega() - 0.6_DFP) .LT. tol, &
          "SetPrecondSSOR without argument")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
