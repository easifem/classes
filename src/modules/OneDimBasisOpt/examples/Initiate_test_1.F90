!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a H1 Lagrange OneDimBasisOpt with a quadrature order

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  baseContinuity="H1", baseInterpolation="LagrangeInterpolation", &
  ipType=ipopt%Equidistance, basisType=polyopt%Monomial, order=2_I4B, &
  quadratureType=ipopt%GaussLegendre, quadratureOrder=4_I4B)

! Test 1: order and total DOF
BLOCK
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is 2")
  CALL OK(obj%GetTotalDOF() .EQ. 3_I4B, "tdof is order + 1")
END BLOCK

! Test 2: names are stored in short upper-case form
BLOCK
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "baseContinuity is H1")
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
          "baseInterpolation is LAGR")
END BLOCK

! Test 3: quadrature order 4 with Gauss-Legendre gives 3 points
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 4_I4B, "quadrature order is 4")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, &
          "3 Gauss-Legendre points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
