!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get parameters of OneDimQuadratureOpt with GetParam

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

CALL obj%Initiate(quadratureType=qpopt%GaussUltraSpherical, nips=3_I4B, &
                  lambda=1.25_DFP)

! Test 1: integer parameters
BLOCK
  INTEGER(I4B) :: qtype, order, nips
  CALL obj%GetParam(quadratureType=qtype, order=order, nips=nips)
  CALL OK(qtype .EQ. qpopt%GaussUltraSpherical, "quadratureType")
  CALL OK(order .EQ. 0_I4B, "order is the default 0")
  CALL OK(nips .EQ. 3_I4B, "nips")
END BLOCK

! Test 2: real parameters and default reference element
BLOCK
  REAL(DFP) :: lambda, coord(1, 2)
  CHARACTER(1) :: domain
  CALL obj%GetParam(lambda=lambda, refelemCoord=coord, &
                    refelemDomain=domain)
  CALL OK(ABS(lambda - 1.25_DFP) .LT. 1.0E-12_DFP, "lambda")
  CALL OK(ABS(coord(1, 1) + 1.0_DFP) .LT. 1.0E-12_DFP .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "coord is [-1,1]")
  CALL OK(domain .EQ. "B", "domain is B")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
