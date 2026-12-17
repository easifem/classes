!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Quadrature points of a tetrahedron element
!
! GetQuadraturePoints of a TetrahedronH1LagrangeFE_ returns the rule of
! its quadrature options. For order 6 it has
! QuadratureNumber_Tetrahedron(6) points, and the weights add up to the
! volume of the reference tetrahedron.
!
! Changes:
!
! - 2026-12-17: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  NewFE => TetrahedronH1LagrangeFEPointer
USE TetrahedronInterpolationUtility, ONLY: QuadratureNumber_Tetrahedron
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FE_), POINTER :: obj
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: coord(3, 8), a(3), b(3), c(3), volume
INTEGER(I4B) :: n, nrow, ncol

obj => NewFE(order=1_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[6_I4B])

CALL obj%GetQuadraturePoints(quad)
n = GetTotalQuadraturePoints(quad)
CALL OK(quad%txi .EQ. 3_I4B, "Quadrature has three coordinates")
CALL OK(n .EQ. QuadratureNumber_Tetrahedron(order=6, quadType=0), &
        "Quadrature has the points of order 6")
CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
        "Same count as GetTotalQuadraturePoints")

CALL obj%opt%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
a = coord(:, 2) - coord(:, 1)
b = coord(:, 3) - coord(:, 1)
c = coord(:, 4) - coord(:, 1)
volume = ABS(a(1) * (b(2) * c(3) - b(3) * c(2)) &
             - a(2) * (b(1) * c(3) - b(3) * c(1)) &
             + a(3) * (b(1) * c(2) - b(2) * c(1))) / 6.0_DFP
CALL OK(ABS(SUM(quad%points(4, 1:n)) - volume) .LT. tol, &
        "Weights add up to the volume of the reference tetrahedron")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
