!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Initiate a spectral Lagrange element by arguments

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

! With isSpectral the quadrature points are the interpolation points.
! The quadrature type is ipType and the rule has order + 1 points.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=ipopt%GaussLegendreLobatto, &
                  isSpectral=math%yes)

! Test 1: the rule has one point per degree of freedom
BLOCK
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

! Test 2: the quadrature type is the interpolation point type
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "quadrature type is GLL")
END BLOCK

! Test 3: the rule of a spectral element follows the order
BLOCK
  CALL obj%SetOrder(order=5_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "6 points")
END BLOCK

! Test 4: with isSpectral=.FALSE. the quadrature arguments set the rule
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=3_I4B, ipType=ipopt%GaussLegendreLobatto, &
                    quadratureType=ipopt%GaussLegendre, &
                    quadratureOrder=2_I4B, isSpectral=math%no)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "2 points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
