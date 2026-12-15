!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing the real default values after Initiate
!
! Real options that are not given get their default values.
! The defaults have full DFP precision, so the checks are exact.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: tolerances of the solver
BLOCK
  REAL(DFP) :: atol

  CALL obj%GetParam(atol=atol)
  CALL OK(atol .EQ. 1.0E-8_DFP, "default atol")
  CALL OK(obj%GetRelativeTolerance() .EQ. 1.0E-8_DFP, "default rtol")
END BLOCK

! Test 2: parameters of the hybrid preconditioner
BLOCK
  CALL OK(obj%GetHybridTol() .EQ. 1.0E-3_DFP, "default hybrid_tol")
  CALL OK(obj%GetHybridOmega() .EQ. 1.5_DFP, "default hybrid_omega")
END BLOCK

! Test 3: parameters of the other preconditioners
BLOCK
  CALL OK(obj%GetIsAlpha() .EQ. 1.0_DFP, "default is_alpha")
  CALL OK(obj%GetSainvDrop() .EQ. 0.05_DFP, "default sainv_drop")
  CALL OK(obj%GetSaamgTheta() .EQ. 0.05_DFP, "default saamg_theta")
  CALL OK(obj%GetIlucDrop() .EQ. 0.05_DFP, "default iluc_drop")
  CALL OK(obj%GetIlucRate() .EQ. 5.0_DFP, "default iluc_rate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
