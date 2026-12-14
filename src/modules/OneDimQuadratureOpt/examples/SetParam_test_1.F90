!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set parameters of OneDimQuadratureOpt with SetParam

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

! Test 1: order sets the size of the rule
BLOCK
  CALL obj%SetParam(quadratureType=qpopt%GaussLegendre, order=7_I4B)
  CALL OK(obj%GetQuadratureOrder() .EQ. 7_I4B, "order is 7")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
END BLOCK

! Test 2: parameters you do not pass stay unchanged
BLOCK
  INTEGER(I4B) :: qtype
  REAL(DFP) :: beta
  CALL obj%SetParam(beta=0.25_DFP)
  CALL obj%GetParam(quadratureType=qtype, beta=beta)
  CALL OK(qtype .EQ. qpopt%GaussLegendre, "type is unchanged")
  CALL OK(obj%GetQuadratureOrder() .EQ. 7_I4B, "order is unchanged")
  CALL OK(ABS(beta - 0.25_DFP) .LT. 1.0E-12_DFP, "beta is set")
END BLOCK

! Test 3: reference coordinates and domain
BLOCK
  REAL(DFP) :: coord(1, 2)
  CHARACTER(1) :: domain
  CALL obj%SetParam(refelemCoord=RESHAPE([0.0_DFP, 1.0_DFP], [1, 2]), &
                    refelemDomain="U")
  CALL obj%GetParam(refelemCoord=coord, refelemDomain=domain)
  CALL OK(ABS(coord(1, 1)) .LT. 1.0E-12_DFP .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "coord is [0,1]")
  CALL OK(domain .EQ. "U", "domain is U")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
