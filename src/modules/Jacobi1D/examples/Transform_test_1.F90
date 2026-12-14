!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Transform method of JacobiSpace1D class

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: I4B
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(JacobiSpace1D_) :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: expect(0:n) = &
                        [1.0_DFP / 3.0_DFP, 0.0_DFP, 2.0_DFP / 3.0_DFP]

CALL e%SetQuietMode(math%yes)

! Legendre space; f(x) = x^2 = (1/3) P0 + (2/3) P2
obj = JacobiSpace1D(alpha=0.0_DFP, beta=0.0_DFP)

! Test 1: transform of nodal values (Orthopol_Transform1)
! use n+1 Gauss points
BLOCK
  REAL(DFP) :: quad(n + 1, 2), ans(0:n)
  quad = obj%GetQuadrature(n=n + 1, quadType=Gauss)
  ans = obj%Transform(n=n, coeff=quad(:, 1)**2, x=quad(:, 1), &
                      w=quad(:, 2), quadType=Gauss)
  CALL OK(ALL(ABS(ans - expect) .LT. tol), &
          "Transform: nodal values of x^2")
END BLOCK

! Test 2: transform of a function on [-1, 1] (Orthopol_Transform2)
BLOCK
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n)
  f => func
  ans = obj%Transform(n=n, f=f, quadType=Gauss, x1=-1.0_DFP, &
                      x2=1.0_DFP)
  CALL OK(ALL(ABS(ans - expect) .LT. tol), &
          "Transform: function x^2")
  NULLIFY (f)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

PURE FUNCTION func(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x**2
END FUNCTION func

END PROGRAM main
