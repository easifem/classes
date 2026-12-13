!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a one-dimensional finite element by arguments

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object is not initiated")
END BLOCK

! Order 2 Lagrange element with a Gauss-Legendre rule of order 6.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=ipopt%Equidistance, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)

! Test 2: the object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "object is initiated")
END BLOCK

! Test 3: basis parameters
BLOCK
  INTEGER(I4B) :: ipType
  CALL obj%GetParam(ipType=ipType)
  CALL OK(obj%GetOrder() .EQ. 2_I4B, "order is 2")
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType is equidistance")
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "continuity is H1")
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", "interpolation is LAGR")
END BLOCK

! Test 4: quadrature parameters
BLOCK
  INTEGER(I4B) :: qtype
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. ipopt%GaussLegendre, "quadrature type is GL")
  CALL OK(obj%GetQuadratureOrder() .EQ. 6_I4B, "quadrature order is 6")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
