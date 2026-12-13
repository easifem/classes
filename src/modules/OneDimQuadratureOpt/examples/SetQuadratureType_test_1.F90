!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetQuadratureType changes the family of the rule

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

CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=3_I4B)

! Test 1: Gauss-Legendre-Lobatto needs one more point for order 3
BLOCK
  INTEGER(I4B) :: qtype
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 2_I4B, "GL: 2 points")
  CALL obj%SetQuadratureType(quadratureType=qpopt%GaussLegendreLobatto)
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. qpopt%GaussLegendreLobatto, "type is GLL")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "GLL: 3 points")
END BLOCK

! Test 2: Jacobi parameters are set with the type
BLOCK
  REAL(DFP) :: alpha, beta
  CALL obj%SetQuadratureType(quadratureType=qpopt%GaussJacobi, &
                             alpha=1.0_DFP, beta=0.5_DFP)
  CALL obj%GetParam(alpha=alpha, beta=beta)
  CALL OK(ABS(alpha - 1.0_DFP) .LT. 1.0E-12_DFP, "alpha")
  CALL OK(ABS(beta - 0.5_DFP) .LT. 1.0E-12_DFP, "beta")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
