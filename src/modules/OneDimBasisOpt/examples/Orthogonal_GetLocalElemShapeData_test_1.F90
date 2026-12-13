!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Local shape data of the Legendre orthogonal basis

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: x(:)

CALL e%SetQuietMode(math%yes)

! Order 2 Legendre: P0 = 1, P1 = x, P2 = (3x^2 - 1)/2.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Orthogonal", &
                  basisType=polyopt%Legendre, order=2_I4B, &
                  quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=4_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Orthogonal_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
x = quad%points(1, :)

! Test 1: sizes
BLOCK
  CALL OK(elemsd%nns .EQ. 3_I4B, "nns is 3")
  CALL OK(elemsd%nips .EQ. 3_I4B, "nips is 3")
END BLOCK

! Test 2: values of the Legendre polynomials
BLOCK
  CALL OK(ALL(ABS(elemsd%N(1, :) - 1.0_DFP) .LT. tol), "P0 = 1")
  CALL OK(ALL(ABS(elemsd%N(2, :) - x) .LT. tol), "P1 = x")
  CALL OK(ALL(ABS(elemsd%N(3, :) - 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)) &
              .LT. tol), "P2 = (3x^2-1)/2")
END BLOCK

! Test 3: derivatives of the Legendre polynomials
BLOCK
  CALL OK(ALL(ABS(elemsd%dNdXi(1, 1, :)) .LT. tol), "P0' = 0")
  CALL OK(ALL(ABS(elemsd%dNdXi(2, 1, :) - 1.0_DFP) .LT. tol), "P1' = 1")
  CALL OK(ALL(ABS(elemsd%dNdXi(3, 1, :) - 3.0_DFP * x) .LT. tol), &
          "P2' = 3x")
END BLOCK

! Test 4: P1 and P2 are orthogonal to P0
BLOCK
  CALL OK(ABS(SUM(elemsd%ws * elemsd%N(2, :))) .LT. tol, "int P1 = 0")
  CALL OK(ABS(SUM(elemsd%ws * elemsd%N(3, :))) .LT. tol, "int P2 = 0")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
