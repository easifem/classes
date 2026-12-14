!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Local shape data of linear and quadratic Lagrange basis

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: linear basis, N1 = (1-x)/2, N2 = (1+x)/2
BLOCK
  TYPE(OneDimBasisOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd
  REAL(DFP) :: x(2)
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=ipopt%Equidistance, order=1_I4B, &
                    quadratureType=ipopt%GaussLegendre, &
                    quadratureOrder=2_I4B)
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  x = quad%points(1, 1:2)
  CALL OK(elemsd%nns .EQ. 2_I4B .AND. elemsd%nips .EQ. 2_I4B, &
          "nns and nips")
  CALL OK(ALL(ABS(elemsd%N(1, :) - 0.5_DFP * (1.0_DFP - x)) .LT. tol), &
          "N1 = (1-x)/2")
  CALL OK(ALL(ABS(elemsd%N(2, :) - 0.5_DFP * (1.0_DFP + x)) .LT. tol), &
          "N2 = (1+x)/2")
  CALL OK(ALL(ABS(elemsd%dNdXi(1, 1, :) + 0.5_DFP) .LT. tol), &
          "dN1/dx = -1/2")
  CALL OK(ALL(ABS(elemsd%dNdXi(2, 1, :) - 0.5_DFP) .LT. tol), &
          "dN2/dx = 1/2")
  CALL OK(ABS(SUM(elemsd%ws) - 2.0_DFP) .LT. tol, "weights sum to 2")
  CALL OK(ALL(ABS(elemsd%NLaplacian) .LT. tol), "zero Laplacian")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: quadratic basis is a partition of unity
BLOCK
  TYPE(OneDimBasisOpt_) :: obj
  TYPE(QuadraturePoint_) :: quad
  TYPE(ElemShapeData_) :: elemsd
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=ipopt%Equidistance, order=2_I4B, &
                    quadratureType=ipopt%GaussLegendre, &
                    quadratureOrder=4_I4B)
  CALL obj%GetQuadraturePoints(quad=quad)
  CALL obj%Lagrange_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  CALL OK(elemsd%nns .EQ. 3_I4B .AND. elemsd%nips .EQ. 3_I4B, &
          "nns and nips")
  CALL OK(ALL(ABS(SUM(elemsd%N, 1) - 1.0_DFP) .LT. tol), &
          "sum of N is 1")
  CALL OK(ALL(ABS(SUM(elemsd%dNdXi(:, 1, :), 1)) .LT. tol), &
          "sum of dN/dx is 0")
  CALL OK(ALL(ABS(SUM(elemsd%NLaplacian, 1)) .LT. tol), &
          "sum of Laplacian is 0")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
