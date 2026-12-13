!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build a Chebyshev polynomial of the first kind by value
!
! ChebyshevFirst1D returns the polynomial T_n as a value.
! With the default scaling, T_3(x) = 4x^3 - 3x, so T_3(0.5) = -1.
! With isMonic, the polynomial is T_3 / 4 = x^3 - 0.75x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ChebyshevFirst1D_) :: obj

CALL e%SetQuietMode(math%yes)

obj = ChebyshevFirst1D(varname="x", n=3_I4B)

! Test 1: order and chain
BLOCK
  CALL OK(obj%GetOrder() .EQ. 3, "order is 3")
  CALL OK(obj%isInitiated(), "isInitiated is true")
END BLOCK

! Test 2: value T_3(0.5) = -1
BLOCK
  CALL OK(ABS(obj%Eval(0.5_DFP) + 1.0_DFP) .LT. tol, "T_3(0.5) = -1")
END BLOCK

! Test 3: monic polynomial x^3 - 0.75x
BLOCK
  TYPE(ChebyshevFirst1D_) :: obj2
  REAL(DFP) :: x
  x = 0.3_DFP
  obj2 = ChebyshevFirst1D(varname="x", n=3_I4B, isMonic=.TRUE.)
  CALL OK(ABS(obj2%Eval(x) - (x**3 - 0.75_DFP * x)) .LT. tol, &
          "monic T_3")
  CALL obj2%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
