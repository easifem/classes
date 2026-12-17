!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Make a Lagrange element spectral with SetParam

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

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=ipopt%Equidistance, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)

! Test 1: the element is not spectral, so quadratureOrder sets the rule
BLOCK
  CALL obj%SetOrder(order=4_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

! Test 2: a spectral element has one quadrature point per DOF
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%SetParam(order=2_I4B, ipType=ipopt%GaussLegendreLobatto, &
                    quadratureType=ipopt%GaussLegendreLobatto, &
                    isSpectral=math%yes)
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "3 points")
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "quadrature type is GLL")
END BLOCK

! Test 3: isSpectral keeps its value when you do not pass it
BLOCK
  CALL obj%SetParam(order=5_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 6_I4B, "6 points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
