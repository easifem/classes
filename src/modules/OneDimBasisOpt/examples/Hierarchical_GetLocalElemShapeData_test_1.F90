!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Local shape data of the hierarchical basis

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

TYPE(OneDimBasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: x(:)

CALL e%SetQuietMode(math%yes)

! Order 3: two vertex functions and two bubble functions.
CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchy", &
                  order=3_I4B, quadratureType=ipopt%GaussLegendre, &
                  quadratureOrder=6_I4B)
CALL obj%GetQuadraturePoints(quad=quad)
CALL obj%Hierarchical_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
x = quad%points(1, :)

! Test 1: sizes
BLOCK
  CALL OK(elemsd%nns .EQ. 4_I4B, "nns is 4")
  CALL OK(elemsd%nips .EQ. 4_I4B, "nips is 4")
  CALL OK(ABS(SUM(elemsd%ws) - 2.0_DFP) .LT. tol, "weights sum to 2")
END BLOCK

! Test 2: vertex functions are linear
BLOCK
  CALL OK(ALL(ABS(elemsd%N(1, :) - 0.5_DFP * (1.0_DFP - x)) .LT. tol), &
          "N1 = (1-x)/2")
  CALL OK(ALL(ABS(elemsd%N(2, :) - 0.5_DFP * (1.0_DFP + x)) .LT. tol), &
          "N2 = (1+x)/2")
  CALL OK(ALL(ABS(elemsd%dNdXi(1, 1, :) + 0.5_DFP) .LT. tol), &
          "dN1/dx = -1/2")
  CALL OK(ALL(ABS(elemsd%dNdXi(2, 1, :) - 0.5_DFP) .LT. tol), &
          "dN2/dx = 1/2")
END BLOCK

! Test 3: vertex functions sum to 1
BLOCK
  CALL OK(ALL(ABS(elemsd%N(1, :) + elemsd%N(2, :) - 1.0_DFP) .LT. tol), &
          "N1 + N2 = 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
