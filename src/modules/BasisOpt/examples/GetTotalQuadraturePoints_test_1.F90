!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalQuadraturePoints matches the generated quadrature

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad

CALL e%SetQuietMode(math%yes)

! Test 1: line with accuracy 5 has three Gauss-Legendre points
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureType=[qp%GaussLegendre], &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[5_I4B])
  CALL obj%Line_GetQuadraturePoints(quad)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 3_I4B, "line: count")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          GetTotalQuadraturePoints(quad), "line: matches quad")
END BLOCK

! Test 2: quadrangle with accuracy 5 has 3 x 3 points
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, quadratureType=[qp%GaussLegendre], &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[5_I4B])
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. 9_I4B, "quadrangle: count")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. &
          GetTotalQuadraturePoints(quad), "quadrangle: matches quad")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
