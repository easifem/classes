!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the cell quadrature points of a triangle element
!
! GetQuadraturePoints is implemented by the child class. For a triangle
! each column of quad%points holds two reference coordinates and one
! weight. The weights are positive. Their sum is the area of the
! reference triangle, computed here from GetRefElemCoord.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: coords(3, 3), refArea
INTEGER(I4B) :: nrow, ncol, nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

CALL obj%GetRefElemCoord(ans=coords, nrow=nrow, ncol=ncol)
refArea = 0.5_DFP * ABS((coords(1, 2) - coords(1, 1)) * &
                        (coords(2, 3) - coords(2, 1)) - &
                        (coords(1, 3) - coords(1, 1)) * &
                        (coords(2, 2) - coords(2, 1)))

CALL obj%GetQuadraturePoints(quad=quad)
nips = SIZE(quad%points, 2)

! Test 1: two coordinates and one weight per point
BLOCK
  CALL OK(quad%txi .EQ. 2_I4B, "txi is 2")
  CALL OK(SIZE(quad%points, 1) .EQ. 3_I4B, "three rows")
  CALL OK(nips .EQ. obj%GetTotalQuadraturePoints(), "point count")
END BLOCK

! Test 2: positive weights that sum to the reference area
BLOCK
  CALL OK(ALL(quad%points(3, 1:nips) .GT. 0.0_DFP), "positive weights")
  CALL OK(ABS(SUM(quad%points(3, 1:nips)) - refArea) .LT. tol, &
          "weights sum to reference area")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
