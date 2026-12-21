!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Interpolation points of a hexahedron element
!
! GetInterpolationPoints returns the points of orders p, q and r on the
! hexahedron xij, vertices first. The test uses the box
! [0, 2] x [0, 1] x [0, 3].
!
! - Equidistant points of order 2 are the 27 points of the grid with
!   steps 1, 1/2 and 3/2. Their mean is the centre (1, 1/2, 3/2).
! - Orders 1, 2 and 3 give 2 * 3 * 4 = 24 points.
! - Order 0 gives the centroid only.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: centre(3) = [1.0_DFP, 0.5_DFP, 1.5_DFP]
TYPE(FE_) :: obj
REAL(DFP) :: xij(3, 8), points(3, 64)
INTEGER(I4B) :: nrow, ncol

xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 3) = [2.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5) = [0.0_DFP, 0.0_DFP, 3.0_DFP]
xij(:, 6) = [2.0_DFP, 0.0_DFP, 3.0_DFP]
xij(:, 7) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
xij(:, 8) = [0.0_DFP, 1.0_DFP, 3.0_DFP]

! Test 1: order 2, equidistant points
CALL obj%GetInterpolationPoints(xij=xij, ans=points, &
                                nrow=nrow, ncol=ncol, order=[2_I4B], &
                                ipType=[TypeInterpolationOpt%Equidistance])
CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 27_I4B, "Order 2 has 27 points")
CALL OK(ALL(ABS(points(1:3, 1:8) - xij) .LT. tol), "Vertices come first")
CALL OK(ALL(ABS(SUM(points(1:3, 1:27), DIM=2) / 27.0_DFP - centre) &
            .LT. tol), "Mean of the points is the centre")
CALL OK(ALL(ABS(points(1, 1:27) - ANINT(points(1, 1:27))) .LT. tol) &
        .AND. ALL(ABS(2.0_DFP * points(2, 1:27) &
                      - ANINT(2.0_DFP * points(2, 1:27))) .LT. tol) &
        .AND. ALL(ABS(points(3, 1:27) / 1.5_DFP &
                      - ANINT(points(3, 1:27) / 1.5_DFP)) .LT. tol), &
        "Points lie on the grid")

! Test 2: one order per direction
CALL obj%GetInterpolationPoints(xij=xij, ans=points, &
                                nrow=nrow, ncol=ncol, &
                                order=[1_I4B, 2_I4B, 3_I4B], &
                                ipType=[TypeInterpolationOpt%Equidistance])
CALL OK(ncol .EQ. 24_I4B, "Orders 1, 2, 3 have 24 points")
CALL OK(ALL(ABS(points(1:3, 1:8) - xij) .LT. tol), &
        "Orders 1, 2, 3: vertices come first")
CALL OK(ALL(ABS(SUM(points(1:3, 1:24), DIM=2) / 24.0_DFP - centre) &
            .LT. tol), "Orders 1, 2, 3: mean of the points is the centre")

! Test 3: order 0 gives the centroid
CALL obj%GetInterpolationPoints(xij=xij, ans=points, &
                                nrow=nrow, ncol=ncol, order=[0_I4B], &
                                ipType=[TypeInterpolationOpt%Equidistance])
CALL OK(ncol .EQ. 1_I4B, "Order 0 has one point")
CALL OK(ALL(ABS(points(1:3, 1) - centre) .LT. tol), &
        "Order 0 gives the centroid")
END PROGRAM main
