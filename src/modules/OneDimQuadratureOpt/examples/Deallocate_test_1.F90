!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate resets OneDimQuadratureOpt to its default values

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(quadratureType=qpopt%GaussLegendreLobatto, &
                  order=4_I4B, alpha=0.5_DFP, lambda=1.5_DFP, &
                  refelemCoord=RESHAPE([0.0_DFP, 1.0_DFP], [1, 2]), &
                  refelemDomain="U")
CALL obj%DEALLOCATE()

! Test 1: type is Gauss-Legendre and order is 0
BLOCK
  INTEGER(I4B) :: qtype, order, nips
  CALL obj%GetParam(quadratureType=qtype, order=order, nips=nips)
  CALL OK(qtype .EQ. qpopt%GaussLegendre, "type is GaussLegendre")
  CALL OK(order .EQ. 0_I4B, "order is 0")
  CALL OK(nips .EQ. 0_I4B, "nips is 0")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "isOrder is false")
END BLOCK

! Test 2: parameters and biunit domain are restored
BLOCK
  REAL(DFP) :: alpha, lambda, coord(1, 2)
  CHARACTER(1) :: domain
  CALL obj%GetParam(alpha=alpha, lambda=lambda, refelemCoord=coord, &
                    refelemDomain=domain)
  CALL OK(ABS(alpha) .LT. 1.0E-12_DFP, "alpha is 0")
  CALL OK(ABS(lambda - 0.5_DFP) .LT. 1.0E-12_DFP, "lambda is 0.5")
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. 1.0E-12_DFP .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "coord is [-1,1]")
  CALL OK(domain .EQ. "B", "domain is B")
END BLOCK

END PROGRAM main
