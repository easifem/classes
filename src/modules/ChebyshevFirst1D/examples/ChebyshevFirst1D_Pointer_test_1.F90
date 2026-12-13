!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build a Chebyshev polynomial of the first kind as a pointer
!
! ChebyshevFirst1D_Pointer allocates the polynomial T_n and returns a
! pointer to it. T_2(x) = 2x^2 - 1 and T_3(x) = 4x^3 - 3x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_Pointer
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CLASS(ChebyshevFirst1D_), POINTER :: obj

CALL e%SetQuietMode(math%yes)

obj => ChebyshevFirst1D_Pointer(varname="x", n=3_I4B)

! Test 1: the pointer is associated and has order 3
BLOCK
  CALL OK(ASSOCIATED(obj), "pointer is associated")
  CALL OK(obj%GetOrder() .EQ. 3, "order is 3")
END BLOCK

! Test 2: values of T_3 at several points
BLOCK
  REAL(DFP) :: xs(4), x
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  xs = [-1.0_DFP, -0.4_DFP, 0.5_DFP, 1.0_DFP]
  isok = .TRUE.
  DO ii = 1, SIZE(xs)
    x = xs(ii)
    isok = isok .AND. ABS(obj%Eval(x) - (4.0_DFP * x**3 - 3.0_DFP * x)) &
           .LT. tol
  END DO
  CALL OK(isok, "T_3(x) = 4x^3 - 3x")
END BLOCK

! Test 3: the polynomial of order 2 in the chain
BLOCK
  CLASS(ChebyshevFirst1D_), POINTER :: p2
  REAL(DFP) :: x
  x = 0.7_DFP
  p2 => ChebyshevFirst1D_Pointer(varname="x", n=2_I4B)
  CALL OK(ABS(p2%Eval(x) - (2.0_DFP * x**2 - 1.0_DFP)) .LT. tol, &
          "T_2(x) = 2x^2 - 1")
  CALL p2%DEALLOCATE()
  DEALLOCATE (p2)
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
