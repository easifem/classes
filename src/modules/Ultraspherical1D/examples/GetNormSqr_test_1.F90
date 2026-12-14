!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Squared norm with GetNormSqr
!
! For lambda = 1 the weight is sqrt(1-x^2) and every polynomial has the
! squared norm pi/2. For lambda = 0.5 (Legendre) the squared norm of
! degree n is 2/(2n+1).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: lambda = 1 gives pi/2 for degree 0 and 3
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=1.0_DFP)
  CALL OK(ABS(obj%GetNormSqr(0_I4B) - pi / 2.0_DFP) .LT. tol, &
          "h(0) = pi/2")
  CALL OK(ABS(obj%GetNormSqr(3_I4B) - pi / 2.0_DFP) .LT. tol, &
          "h(3) = pi/2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: lambda = 0.5 gives 2/(2n+1)
BLOCK
  TYPE(UltrasphericalSpace1D_) :: obj
  obj = UltrasphericalSpace1D(lambda=0.5_DFP)
  CALL OK(ABS(obj%GetNormSqr(2_I4B) - 0.4_DFP) .LT. tol, "h(2) = 2/5")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
