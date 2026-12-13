!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetInterpolationPoints and GetTotalInterpolationPoints of
!   TriangleH1FE_
!
! The triangle has vertices (0, 0), (3, 0), (0, 3).
! Test 1: order 0 returns one point, the centroid (1, 1).
! Test 2: the Center point type counts one point.
! Test 3: a cubic equidistant triangle has ten points. The first three
! are the vertices.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(TriangleH1LagrangeFE_) :: obj
REAL(DFP) :: xij(2, 3), points(3, 27)
INTEGER(I4B) :: nrow, ncol, count

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [3.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 3.0_DFP]

! Test 1: order 0 gives the centroid
BLOCK
  points = 0.0_DFP
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[0_I4B], &
    ipType=[TypeInterpolationOpt%Equidistance])
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 1_I4B, "order 0: one point")
  CALL OK(ALL(ABS(points(1:2, 1) - 1.0_DFP) .LT. tol), &
          "order 0: point is the centroid")
END BLOCK

! Test 2: Center point type
BLOCK
  count = obj%GetTotalInterpolationPoints( &
          order=[3_I4B], ipType=[TypeInterpolationOpt%Center])
  CALL OK(count .EQ. 1_I4B, "Center: one point")
END BLOCK

! Test 3: cubic equidistant points
BLOCK
  count = obj%GetTotalInterpolationPoints( &
          order=[3_I4B], ipType=[TypeInterpolationOpt%Equidistance])
  CALL OK(count .EQ. 10_I4B, "cubic: ten points")
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[3_I4B], &
    ipType=[TypeInterpolationOpt%Equidistance])
  CALL OK(ncol .EQ. count, "cubic: ncol = 10")
  CALL OK(ALL(ABS(points(1:2, 1:3) - xij) .LT. tol), &
          "cubic: first three points are the vertices")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
