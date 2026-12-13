!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a spectral OneDimBasisOpt

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
INTEGER(I4B) :: qtype

CALL e%SetQuietMode(math%yes)

! With isSpectral the quadrature points are the interpolation points.
! The quadrature type is ipType and nips is order + 1.
CALL obj%Initiate( &
  baseContinuity="H1", baseInterpolation="Lagrange", &
  ipType=ipopt%GaussLegendreLobatto, order=3_I4B, isSpectral=math%yes)

! Test 1: number of quadrature points equals tdof
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "tdof is 4")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, &
          "nips equals tdof")
END BLOCK

! Test 2: quadrature type is the interpolation point type
BLOCK
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendreLobatto, &
          "quadrature type is ipType")
END BLOCK

! Test 3: the quadrature is set by nips, so its order is 0
BLOCK
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "quadrature order is 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
