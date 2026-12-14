!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalQuadraturePoints from an order or from nips

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Gauss-Legendre with order 6 needs 4 points
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, quadratureType=ipopt%GaussLegendre, &
                    quadratureOrder=6_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

! Test 2: nips is returned as given
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, quadratureNips=5_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 5_I4B, "5 points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
