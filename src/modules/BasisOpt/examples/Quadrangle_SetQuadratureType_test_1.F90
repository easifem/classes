!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Quadrangle_SetQuadratureType with one or two types

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: types(3), n
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureType=[qp%GaussLegendre], &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[5_I4B])

! Test 1: one Lobatto type puts points on all four edges
BLOCK
  CALL obj%Quadrangle_SetQuadratureType( &
    quadratureType=[qp%GaussLegendreLobatto])
  CALL obj%GetParam(quadratureType=types)
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  n = GetTotalQuadraturePoints(quad)
  CALL OK(ALL(types(1:2) .EQ. qp%GaussLegendreLobatto), "type stored")
  CALL OK(ABS(MAXVAL(ABS(quad%points(1, 1:n))) - 1.0_DFP) .LT. tol, &
          "x reaches the edges")
  CALL OK(ABS(MAXVAL(ABS(quad%points(2, 1:n))) - 1.0_DFP) .LT. tol, &
          "y reaches the edges")
END BLOCK

! Test 2: Gauss-Legendre in x and Lobatto in y
BLOCK
  CALL obj%Quadrangle_SetQuadratureType( &
    quadratureType1=qp%GaussLegendre, &
    quadratureType2=qp%GaussLegendreLobatto)
  CALL obj%GetParam(quadratureType=types)
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  n = GetTotalQuadraturePoints(quad)
  CALL OK(types(1) .EQ. qp%GaussLegendre, "x type")
  CALL OK(types(2) .EQ. qp%GaussLegendreLobatto, "y type")
  CALL OK(MAXVAL(ABS(quad%points(1, 1:n))) .LT. 1.0_DFP - tol, &
          "x stays inside")
  CALL OK(ABS(MAXVAL(ABS(quad%points(2, 1:n))) - 1.0_DFP) .LT. tol, &
          "y reaches the edges")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
