!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the getters of the preconditioner options
!
! Tests GetIluFill, GetSsorOmega, GetIsM, GetIsAlpha, GetSainvDrop,
! GetSaamgUnsym, GetSaamgTheta, GetIlucDrop, GetIlucRate and
! GetAddsIter of LinSolverOpt.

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

! Test 1: defaults of a new object
BLOCK
  CALL OK(obj%GetIluFill() .EQ. TypeLinSolverOpt%ilu_fill, &
          "GetIluFill default")
  CALL OK(obj%GetSsorOmega() .EQ. TypeLinSolverOpt%ssor_omega, &
          "GetSsorOmega default")
  CALL OK(obj%GetIsM() .EQ. TypeLinSolverOpt%is_m, "GetIsM default")
  CALL OK(obj%GetIsAlpha() .EQ. TypeLinSolverOpt%is_alpha, &
          "GetIsAlpha default")
  CALL OK(obj%GetSainvDrop() .EQ. TypeLinSolverOpt%sainv_drop, &
          "GetSainvDrop default")
  CALL OK(.NOT. obj%GetSaamgUnsym(), "GetSaamgUnsym default")
  CALL OK(obj%GetSaamgTheta() .EQ. TypeLinSolverOpt%saamg_theta, &
          "GetSaamgTheta default")
  CALL OK(obj%GetIlucDrop() .EQ. TypeLinSolverOpt%iluc_drop, &
          "GetIlucDrop default")
  CALL OK(obj%GetIlucRate() .EQ. TypeLinSolverOpt%iluc_rate, &
          "GetIlucRate default")
  CALL OK(obj%GetAddsIter() .EQ. TypeLinSolverOpt%adds_iter, &
          "GetAddsIter default")
END BLOCK

! Test 2: values set by Initiate
BLOCK
  CALL obj%Initiate( &
    engine="NATIVE_SERIAL", p_ilu_fill=2, p_ssor_omega=0.9_DFP, &
    p_is_m=5, p_is_alpha=0.4_DFP, p_sainv_drop=0.15_DFP, &
    p_saamg_unsym=.TRUE., p_saamg_theta=0.12_DFP, &
    p_iluc_drop=0.03_DFP, p_iluc_rate=6.0_DFP, p_adds_iter=7)

  CALL OK(obj%GetIluFill() .EQ. 2, "GetIluFill")
  CALL OK(ABS(obj%GetSsorOmega() - 0.9_DFP) .LT. tol, "GetSsorOmega")
  CALL OK(obj%GetIsM() .EQ. 5, "GetIsM")
  CALL OK(ABS(obj%GetIsAlpha() - 0.4_DFP) .LT. tol, "GetIsAlpha")
  CALL OK(ABS(obj%GetSainvDrop() - 0.15_DFP) .LT. tol, "GetSainvDrop")
  CALL OK(obj%GetSaamgUnsym(), "GetSaamgUnsym")
  CALL OK(ABS(obj%GetSaamgTheta() - 0.12_DFP) .LT. tol, "GetSaamgTheta")
  CALL OK(ABS(obj%GetIlucDrop() - 0.03_DFP) .LT. tol, "GetIlucDrop")
  CALL OK(ABS(obj%GetIlucRate() - 6.0_DFP) .LT. tol, "GetIlucRate")
  CALL OK(obj%GetAddsIter() .EQ. 7, "GetAddsIter")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
