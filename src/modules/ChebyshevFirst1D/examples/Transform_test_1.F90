!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Discrete Chebyshev transform
!
! Transform returns the coefficients c_0..c_n of
! f(x) = sum_k c_k T_k(x).
!
! - Transform(n, coeff, x, w, quadType) takes the values of f at
!   the quadrature points x with weights w.
! - Transform(n, f, quadType, x1, x2) takes a function pointer f.
!
! For f = T_2 the result is [0, 0, 1].
! For f = x^2 = (T_0 + T_2)/2 the result is [1/2, 0, 1/2].

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: math => TypeMathOpt
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D
USE Chebyshev1Space1D_Class, ONLY: Chebyshev1Space1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 2
TYPE(Chebyshev1Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
obj = Chebyshev1Space1D()

! Test 1: nodal values of T_2 at the Gauss points
BLOCK
  REAL(DFP) :: q(n + 1, 2), fval(0:n), ans(0:n)
  q = obj%GetQuadrature(n=n + 1, quadType=Gauss)
  fval = 2.0_DFP * q(:, 1)**2 - 1.0_DFP
  ans = obj%Transform(n=n, coeff=fval, x=q(:, 1), w=q(:, 2), &
                      quadType=Gauss)
  CALL OK(ALL(ABS(ans - [0.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
          "T_2 gives [0, 0, 1]")
END BLOCK

! Test 2: function pointer f(x) = x^2 on [-1, 1]
BLOCK
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n)
  f => Square
  ans = obj%Transform(n=n, f=f, quadType=Gauss, x1=-1.0_DFP, &
                      x2=1.0_DFP)
  CALL OK(ALL(ABS(ans - [0.5_DFP, 0.0_DFP, 0.5_DFP]) .LT. tol), &
          "x^2 gives [1/2, 0, 1/2]")
  NULLIFY (f)
END BLOCK

CONTAINS

PURE FUNCTION Square(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION Square

END PROGRAM main
