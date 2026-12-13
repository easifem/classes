!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the parameters of an element

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimLagrangeFE_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, ipType=ipopt%Equidistance, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)

! Test 1: basis parameters
BLOCK
  INTEGER(I4B) :: order, ipType
  CHARACTER(4) :: cont, interp
  CALL obj%GetParam(order=order, ipType=ipType, baseContinuity=cont, &
                    baseInterpolation=interp)
  CALL OK(order .EQ. 2_I4B, "order is 2")
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType is equidistance")
  CALL OK(TRIM(cont) .EQ. "H1", "continuity is H1")
  CALL OK(interp .EQ. "LAGR", "interpolation is LAGR")
END BLOCK

! Test 2: isInitiated
BLOCK
  LOGICAL(LGT) :: isInit
  CALL obj%GetParam(isInitiated=isInit)
  CALL OK(isInit, "isInitiated is true")
END BLOCK

! Test 3: quadrature parameters
BLOCK
  INTEGER(I4B) :: qtype, qorder
  CALL obj%GetParam(quadratureType=qtype, quadratureOrder=qorder)
  CALL OK(qtype .EQ. ipopt%GaussLegendre, "quadrature type is GL")
  CALL OK(qorder .EQ. 6_I4B, "quadrature order is 6")
END BLOCK

! Test 4: number of quadrature points
BLOCK
  INTEGER(I4B) :: nips
  nips = -1_I4B
  CALL obj%GetParam(quadratureNips=nips)
  CALL OK(nips .EQ. obj%GetTotalQuadraturePoints(), &
          "quadratureNips equals the number of points")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
