!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the space of Chebyshev polynomials as a pointer
!
! Chebyshev1Space1D_Pointer allocates the space and returns a pointer.
! The caller deallocates the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_Pointer
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CLASS(Chebyshev1Space1D_), POINTER :: obj

CALL e%SetQuietMode(math%yes)

obj => Chebyshev1Space1D_Pointer()

! Test 1: the pointer is associated
BLOCK
  CALL OK(ASSOCIATED(obj), "pointer is associated")
END BLOCK

! Test 2: evaluate T_4(0.5) = 8/16 - 8/4 + 1 = -0.5
BLOCK
  CALL OK(ABS(obj%Eval(n=4_I4B, x=0.5_DFP) + 0.5_DFP) .LT. tol, &
          "T_4(0.5) = -0.5")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
