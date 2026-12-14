!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetQuadratureOrder for a normal and a spectral OneDimBasisOpt

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the order sets the number of Gauss-Legendre points
BLOCK
  TYPE(OneDimBasisOpt_) :: obj
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                    quadratureNips=2_I4B)
  CALL obj%SetQuadratureOrder(order=5_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 5_I4B, "quadrature order is 5")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, &
          "order 5 needs 3 Gauss-Legendre points")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a spectral object ignores the order and keeps nips = tdof
BLOCK
  TYPE(OneDimBasisOpt_) :: obj
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=ipopt%GaussLegendreLobatto, order=2_I4B, &
                    isSpectral=math%yes)
  CALL obj%SetQuadratureOrder(order=9_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "nips is tdof")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "quadrature order is 0")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
