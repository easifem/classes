!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing that Deallocate resets the preconditioner options
!
! After Deallocate every option must have its default value.
! This test checks the options that obj_Deallocate does not reset
! today (initx_zeros, bicgstab_ell, sor_omega, p_name and the
! preconditioner parameters). It fails until that bug is fixed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  engine="NATIVE_SERIAL", initx_zeros=.FALSE., bicgstab_ell=4, &
  sor_omega=1.2_DFP, p_name=TypePrecondOpt%ilu, p_ilu_fill=9, &
  p_ssor_omega=0.7_DFP, p_hybrid_maxiter=3, p_is_m=6, &
  p_sainv_drop=0.2_DFP, p_saamg_unsym=.TRUE., p_iluc_rate=2.0_DFP, &
  p_adds=.FALSE., p_adds_iter=4)

CALL obj%DEALLOCATE()

! Test 1: general options are reset
BLOCK
  CALL OK(obj%GetInitxZeros() .EQV. TypeLinSolverOpt%initx_zeros, &
          "Deallocate initx_zeros")
  CALL OK(obj%GetBicgstabEll() .EQ. TypeLinSolverOpt%bicgstab_ell, &
          "Deallocate bicgstab_ell")
  CALL OK(obj%GetSorOmega() .EQ. TypeLinSolverOpt%sor_omega, &
          "Deallocate sor_omega")
  CALL OK(obj%GetPreconditionName() .EQ. TypeLinSolverOpt%p_name, &
          "Deallocate p_name")
END BLOCK

! Test 2: preconditioner parameters are reset
BLOCK
  CALL OK(obj%GetIluFill() .EQ. TypeLinSolverOpt%ilu_fill, &
          "Deallocate ilu_fill")
  CALL OK(obj%GetSsorOmega() .EQ. TypeLinSolverOpt%ssor_omega, &
          "Deallocate ssor_omega")
  CALL OK(obj%GetHybridMaxIter() .EQ. TypeLinSolverOpt%hybrid_maxiter, &
          "Deallocate hybrid_maxiter")
  CALL OK(obj%GetIsM() .EQ. TypeLinSolverOpt%is_m, "Deallocate is_m")
  CALL OK(obj%GetSainvDrop() .EQ. TypeLinSolverOpt%sainv_drop, &
          "Deallocate sainv_drop")
  CALL OK(obj%GetSaamgUnsym() .EQV. TypeLinSolverOpt%saamg_unsym, &
          "Deallocate saamg_unsym")
  CALL OK(obj%GetIlucRate() .EQ. TypeLinSolverOpt%iluc_rate, &
          "Deallocate iluc_rate")
  CALL OK(obj%GetAddsIter() .EQ. TypeLinSolverOpt%adds_iter, &
          "Deallocate adds_iter")
END BLOCK

END PROGRAM main
