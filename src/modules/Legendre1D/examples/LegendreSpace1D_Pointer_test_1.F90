!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a pointer to a Legendre space
!
! LegendreSpace1D_Pointer() allocates a new LegendreSpace1D_ and
! returns a pointer to it. The caller deallocates the pointer.
! A parent class pointer dispatches to the Legendre methods.

PROGRAM main
USE AbstractOrthopolSpace1D_Class, ONLY: AbstractOrthopolSpace1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_
USE LegendreSpace1D_Class, ONLY: LegendreSpace1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the pointer is associated and gives Legendre values
BLOCK
  CLASS(LegendreSpace1D_), POINTER :: ptr

  ptr => LegendreSpace1D_Pointer()
  CALL OK(ASSOCIATED(ptr), "pointer is associated")
  CALL OK(ABS(ptr%GetNormSqr(n=1_I4B) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "norm of P1 is 2/3")
  DEALLOCATE (ptr)
END BLOCK

! Test 2: a parent class pointer calls the Legendre method
BLOCK
  CLASS(AbstractOrthopolSpace1D_), POINTER :: aptr

  aptr => LegendreSpace1D_Pointer()
  CALL OK(ABS(aptr%GetNormSqr(n=2_I4B) - 0.4_DFP) .LT. tol, &
          "parent pointer: norm of P2 is 2/5")
  DEALLOCATE (aptr)
END BLOCK

END PROGRAM main
