!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate OneDimQuadratureOpt by order or by number of points

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Gauss-Legendre rule of order 5 has 3 points
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  INTEGER(I4B) :: qtype
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendre, order=5_I4B)
  CALL obj%GetParam(quadratureType=qtype)
  CALL OK(qtype .EQ. qpopt%GaussLegendre, "quadrature type")
  CALL OK(obj%GetQuadratureOrder() .EQ. 5_I4B, "order is 5")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "3 points")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: number of points given directly
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  CALL obj%Initiate(quadratureType=qpopt%GaussLegendreLobatto, &
                    nips=4_I4B)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 4_I4B, "4 points")
  CALL OK(obj%GetQuadratureOrder() .EQ. 0_I4B, "order is 0")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Jacobi parameters and reference domain
BLOCK
  TYPE(OneDimQuadratureOpt_) :: obj
  REAL(DFP) :: alpha, beta, lambda, coord(1, 2)
  CHARACTER(1) :: domain
  CALL obj%Initiate(quadratureType=qpopt%GaussJacobi, order=3_I4B, &
                    alpha=1.0_DFP, beta=2.0_DFP, lambda=0.75_DFP, &
                    refelemCoord=RESHAPE([0.0_DFP, 1.0_DFP], [1, 2]), &
                    refelemDomain="U")
  CALL obj%GetParam(alpha=alpha, beta=beta, lambda=lambda, &
                    refelemCoord=coord, refelemDomain=domain)
  CALL OK(ABS(alpha - 1.0_DFP) .LT. 1.0E-12_DFP, "alpha")
  CALL OK(ABS(beta - 2.0_DFP) .LT. 1.0E-12_DFP, "beta")
  CALL OK(ABS(lambda - 0.75_DFP) .LT. 1.0E-12_DFP, "lambda")
  CALL OK(ABS(coord(1, 1)) .LT. 1.0E-12_DFP .AND. &
          ABS(coord(1, 2) - 1.0_DFP) .LT. 1.0E-12_DFP, "refelemCoord")
  CALL OK(domain .EQ. "U", "refelemDomain")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
