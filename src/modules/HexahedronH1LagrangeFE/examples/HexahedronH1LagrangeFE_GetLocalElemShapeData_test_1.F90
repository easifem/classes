!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Shape data on the reference hexahedron
!
! GetLocalElemShapeData of a quadratic hexahedron gives 27 functions at
! the quadrature points. They add up to 1, their gradients add up to 0,
! and the weights add up to the volume 8 of the biunit cube.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE HexahedronH1LagrangeFE_Class, ONLY: &
  NewFE => HexahedronH1LagrangeFEPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FE_), POINTER :: obj
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: nns, nips

obj => NewFE(order=2_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])

CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
nns = shapes%nns
nips = shapes%nips

CALL OK(nns .EQ. 27_I4B, "27 functions")
CALL OK(nips .EQ. obj%GetTotalQuadraturePoints(), "One column per point")
CALL OK(ALL(ABS(SUM(shapes%N(1:nns, 1:nips), DIM=1) - 1.0_DFP) .LT. tol), &
        "Functions add up to 1")
CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:nns, 1:3, 1:nips), DIM=1)) .LT. tol), &
        "Gradients add up to 0")
CALL OK(ABS(SUM(shapes%ws(1:nips)) - 8.0_DFP) .LT. tol, &
        "Weights add up to the volume 8")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
