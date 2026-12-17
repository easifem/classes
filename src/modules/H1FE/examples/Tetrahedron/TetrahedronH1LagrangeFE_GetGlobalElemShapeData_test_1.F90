!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetGlobalElemShapeData of TetrahedronH1LagrangeFE_
!
! Maps quadratic shapes to an affine tetrahedron with a linear geometry.
! The physical gradients add up to zero, the physical points lie in the
! cell, and the weights times the Jacobian add up to the volume.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  NewFE => TetrahedronH1LagrangeFEPointer
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(FE_), POINTER :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: xij(3, 4)
INTEGER(I4B) :: nips

CALL e%SetQuietMode(math%yes)

! A unit tetrahedron scaled by 2; its volume is 8 / 6
xij = 0.0_DFP
xij(1, 2) = 2.0_DFP
xij(2, 3) = 2.0_DFP
xij(3, 4) = 2.0_DFP

obj => NewFE(order=2_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])
geo => NewFE(order=1_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])

CALL obj%GetQuadraturePoints(quad)
CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
CALL obj%GetGlobalElemShapeData(elemsd=shapes, xij=xij, geoelemsd=geoShapes)
nips = shapes%nips

CALL OK(ALL(ABS(SUM(shapes%dNdXt(1:10, 1:3, 1:nips), DIM=1)) .LT. tol), &
        "physical gradients add up to zero")
CALL OK(ALL(shapes%coord(1:3, 1:nips) .GT. 0.0_DFP) .AND. &
        ALL(SUM(shapes%coord(1:3, 1:nips), DIM=1) .LT. 2.0_DFP), &
        "physical points lie in the cell")
CALL OK(ABS(SUM(shapes%ws(1:nips) * shapes%js(1:nips)) - 8.0_DFP / 6.0_DFP) &
        .LT. tol, "weights times Jacobian give the volume")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
DEALLOCATE (obj, geo)
END PROGRAM main
