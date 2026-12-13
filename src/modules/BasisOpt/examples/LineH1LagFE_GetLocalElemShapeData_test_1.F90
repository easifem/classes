!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: LineH1LagFE_GetLocalElemShapeData with isotropic and
!   anisotropic order

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: elemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])
CALL obj%Line_GetQuadraturePoints(quad)

! Test 1: quadratic basis: three functions, sum one, gradients sum zero
BLOCK
  INTEGER(I4B) :: n

  CALL obj%LineH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  n = elemsd%nips
  CALL OK(elemsd%nns .EQ. 3_I4B, "isotropic: three functions")
  CALL OK(ALL(ABS(SUM(elemsd%N(1:3, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          "isotropic: partition of unity")
  CALL OK(ALL(ABS(SUM(elemsd%dNdXi(1:3, 1, 1:n), DIM=1)) .LT. tol), &
          "isotropic: gradients sum to zero")
END BLOCK

! Test 2: anisotropic order 3 must give a cubic basis.
! This checks that anisoOrder is used, not only order.
BLOCK
  INTEGER(I4B) :: n

  CALL obj%SetAnisotropicOrder(anisoOrder=[3_I4B])
  CALL obj%LineH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  n = elemsd%nips
  CALL OK(elemsd%nns .EQ. 4_I4B, "anisotropic: four functions")
  CALL OK(ALL(ABS(SUM(elemsd%N(1:4, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          "anisotropic: partition of unity")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
