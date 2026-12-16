!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: SetOrder updates the quadrature rule of a spectral object

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: spec, obj

CALL e%SetQuietMode(math%yes)

! Test 1: a spectral object has one quadrature point per DOF
BLOCK
  CALL spec%Initiate( &
    baseContinuity="H1", baseInterpolation="Lagrange", &
    ipType=ipopt%GaussLegendreLobatto, order=2_I4B, isSpectral=math%yes)
  CALL OK(spec%GetTotalQuadraturePoints() .EQ. 3_I4B, "nips is 3")
  CALL spec%SetOrder(order=4_I4B)
  CALL OK(spec%GetTotalDOF() .EQ. 5_I4B, "tdof is 5")
  CALL OK(spec%GetTotalQuadraturePoints() .EQ. 5_I4B, "nips is 5")
END BLOCK

! Test 2: without isSpectral the quadrature rule does not change
BLOCK
  CALL obj%Initiate( &
    baseContinuity="H1", baseInterpolation="Lagrange", order=1_I4B, &
    quadratureType=ipopt%GaussLegendre, quadratureOrder=4_I4B)
  CALL obj%SetOrder(order=4_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 4_I4B, "quadrature order is 4")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "nips is still 3")
END BLOCK

CALL obj%DEALLOCATE()
CALL spec%DEALLOCATE()
END PROGRAM main
