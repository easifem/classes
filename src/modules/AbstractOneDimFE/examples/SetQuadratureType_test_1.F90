!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set the quadrature type of a normal and a spectral element

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the new type changes the number of points for the same order
BLOCK
  TYPE(OneDimLagrangeFE_) :: obj
  INTEGER(I4B) :: qtype
  REAL(DFP) :: qalpha
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureType=ipopt%GaussLegendre, &
                    quadratureOrder=3_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, &
          "order 3 needs 2 Gauss-Legendre points")
  CALL obj%SetQuadratureType(quadratureType=ipopt%GaussLegendreLobatto, &
                             alpha=0.5_DFP)
  CALL obj%GetParam(quadratureType=qtype, quadratureAlpha=qalpha)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "type is GLL")
  CALL OK(ABS(qalpha - 0.5_DFP) .LT. tol, "alpha is set")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, &
          "order 3 needs 3 Gauss-Legendre-Lobatto points")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a spectral element keeps ipType as the quadrature type
BLOCK
  TYPE(OneDimLagrangeFE_) :: obj
  INTEGER(I4B) :: qtype
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=ipopt%GaussLegendreLobatto, order=2_I4B, &
                    isSpectral=math%yes)
  CALL obj%SetQuadratureType(quadratureType=ipopt%GaussLegendre)
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, "type is still ipType")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
