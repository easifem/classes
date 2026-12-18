!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Interpolation points of a tetrahedron element
!
! GetInterpolationPoints returns the points of order p on the
! tetrahedron xij, vertices first. For equidistant points of order 2 on
! the unit tetrahedron there are 10 points: the 4 vertices and the 6 edge
! midpoints. Their mean is the centroid (1/4, 1/4, 1/4). Order 0 gives
! the centroid only.
!
! Changes:
!
! - 2026-12-17: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FE_) :: obj
REAL(DFP) :: xij(3, 4), points(3, 27)
INTEGER(I4B) :: nrow, ncol

xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

! Test 1: order 2, equidistant points
CALL obj%GetInterpolationPoints(xij=xij, ans=points, &
                                nrow=nrow, ncol=ncol, order=[2_I4B], &
                                ipType=[TypeInterpolationOpt%Equidistance])
CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 10_I4B, "Order 2 has 10 points")
CALL OK(ALL(ABS(points(1:3, 1:4) - xij) .LT. tol), "Vertices come first")
CALL OK(ALL(ABS(SUM(points(1:3, 1:10), DIM=2) / 10.0_DFP - 0.25_DFP) &
            .LT. tol), "Mean of the points is the centroid")
CALL OK(ALL(ABS(points(1:3, 5:10) * 2.0_DFP &
                - ANINT(points(1:3, 5:10) * 2.0_DFP)) .LT. tol), &
        "Edge points are midpoints")

! Test 2: order 0 gives the centroid
CALL obj%GetInterpolationPoints(xij=xij, ans=points, &
                                nrow=nrow, ncol=ncol, order=[0_I4B], &
                                ipType=[TypeInterpolationOpt%Equidistance])
CALL OK(ncol .EQ. 1_I4B, "Order 0 has one point")
CALL OK(ALL(ABS(points(1:3, 1) - 0.25_DFP) .LT. tol), &
        "Order 0 gives the centroid")
END PROGRAM main
