!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get parameters of OneDimBasisOpt with GetParam

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  baseContinuity="H1", baseInterpolation="Lagrange", &
  ipType=ipopt%Equidistance, order=2_I4B, &
  quadratureType=ipopt%GaussLegendre, quadratureOrder=3_I4B, &
  quadratureAlpha=0.25_DFP)

! Test 1: basis parameters
BLOCK
  INTEGER(I4B) :: order, tdof, ipType
  CHARACTER(2) :: cont
  CHARACTER(4) :: interp
  CHARACTER(1) :: domain
  LOGICAL(LGT) :: firstCall
  CALL obj%GetParam(order=order, tdof=tdof, ipType=ipType, &
                    baseContinuity=cont, baseInterpolation=interp, &
                    refElemDomain=domain, firstCall=firstCall)
  CALL OK(order .EQ. 2_I4B, "order")
  CALL OK(tdof .EQ. 3_I4B, "tdof")
  CALL OK(ipType .EQ. ipopt%Equidistance, "ipType")
  CALL OK(cont .EQ. "H1", "baseContinuity")
  CALL OK(interp .EQ. "LAGR", "baseInterpolation")
  CALL OK(domain .EQ. "B", "refElemDomain is biunit")
  CALL OK(firstCall, "firstCall is true after Initiate")
END BLOCK

! Test 2: quadrature parameters
BLOCK
  INTEGER(I4B) :: qtype, qorder
  REAL(DFP) :: qalpha
  CALL obj%GetParam(quadratureType=qtype, quadratureOrder=qorder, &
                    quadratureAlpha=qalpha)
  CALL OK(qtype .EQ. ipopt%GaussLegendre, "quadratureType")
  CALL OK(qorder .EQ. 3_I4B, "quadratureOrder")
  CALL OK(ABS(qalpha - 0.25_DFP) .LT. 1.0E-12_DFP, "quadratureAlpha")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
