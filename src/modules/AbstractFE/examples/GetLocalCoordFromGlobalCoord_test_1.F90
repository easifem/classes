!> author: Vikas Sharma, Ph. D.
! date: 2026-12-26
! summary: Inverse geometry map of a triangle and a quadrangle
!
! Known reference points are mapped to the cell with GetInterpolation_.
! GetLocalCoordFromGlobalCoord must give the reference points back.
! The cases are a linear triangle, a distorted bilinear quadrangle,
! the points of one face of the quadrangle, and a curved quadratic
! triangle.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ElemshapeData_Method, ONLY: GetInterpolation_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: linear triangle, points inside the cell
BLOCK
  TYPE(TriangleH1LagrangeFE_) :: geometry
  REAL(DFP) :: xij(2, 3)

  CALL geometry%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                         baseContinuity="H1", baseInterpolation="Lagrange", &
                         order=1_I4B, &
                         ipType=TypeInterpolationOpt%Equidistance, &
                         quadratureIsHomogeneous=.TRUE., &
                         quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

  xij(:, 1) = [1.0_DFP, 0.5_DFP]
  xij(:, 2) = [3.0_DFP, 1.0_DFP]
  xij(:, 3) = [1.5_DFP, 2.5_DFP]

  CALL CheckCellPoints(geometry, xij, "linear triangle")
  CALL geometry%DEALLOCATE()
END BLOCK

! Test 2: distorted bilinear quadrangle, points inside the cell
BLOCK
  TYPE(QuadrangleH1LagrangeFE_) :: geometry
  REAL(DFP) :: xij(2, 4)

  CALL geometry%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                         baseContinuity="H1", baseInterpolation="Lagrange", &
                         order=1_I4B, &
                         ipType=TypeInterpolationOpt%Equidistance, &
                         quadratureIsHomogeneous=.TRUE., &
                         quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP]
  xij(:, 3) = [2.5_DFP, 1.8_DFP]
  xij(:, 4) = [-0.3_DFP, 1.2_DFP]

  CALL CheckCellPoints(geometry, xij, "bilinear quadrangle")
  CALL CheckFacePoints(geometry, xij, 2_I4B, "bilinear quadrangle")
  CALL geometry%DEALLOCATE()
END BLOCK

! Test 3: curved quadratic triangle, points inside the cell
BLOCK
  TYPE(TriangleH1LagrangeFE_) :: geometry
  REAL(DFP) :: xij(2, 6)

  CALL geometry%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                         baseContinuity="H1", baseInterpolation="Lagrange", &
                         order=2_I4B, &
                         ipType=TypeInterpolationOpt%Equidistance, &
                         quadratureIsHomogeneous=.TRUE., &
                         quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

  ! vertices, then the midpoints of the edges 1-2, 2-3 and 3-1
  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP]
  xij(:, 3) = [0.0_DFP, 2.0_DFP]
  xij(:, 4) = [1.0_DFP, -0.15_DFP]
  xij(:, 5) = [1.1_DFP, 1.1_DFP]
  xij(:, 6) = [-0.1_DFP, 1.0_DFP]

  CALL CheckCellPoints(geometry, xij, "curved triangle")
  CALL geometry%DEALLOCATE()
END BLOCK

CONTAINS

! Map the cell quadrature points and invert the map
SUBROUTINE CheckCellPoints(geometry, xij, label)
  CLASS(AbstractFE_), INTENT(INOUT) :: geometry
  REAL(DFP), INTENT(IN) :: xij(:, :)
  CHARACTER(*), INTENT(IN) :: label

  TYPE(ElemShapeData_) :: elemsd, work
  TYPE(QuadraturePoint_) :: quad, workQuad
  REAL(DFP) :: x(3, 50), xi(3, 50), ref(3, 50)
  INTEGER(I4B) :: nrow, ncol, nips, xr, xc, rr, rc

  CALL geometry%GetQuadraturePoints(quad=quad)
  CALL geometry%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  nips = elemsd%nips

  CALL GetInterpolation_(obj=elemsd, ans=x, val=xij, nrow=nrow, ncol=ncol)

  CALL geometry%GetLocalCoordFromGlobalCoord( &
    xij=xij, x=x(1:nrow, 1:ncol), xi=xi, nrow=xr, ncol=xc, &
    quad=workQuad, elemsd=work)

  CALL OK(xr .EQ. 2_I4B, label//": nrow is 2")
  CALL OK(xc .EQ. nips, label//": ncol is nips")
  CALL GetQuadraturePoints_(obj=quad, points=ref, nrow=rr, ncol=rc)
  CALL OK(ALL(ABS(xi(1:2, 1:nips) - ref(1:2, 1:nips)) .LT. tol), &
          label//": reference points recovered")
END SUBROUTINE CheckCellPoints

! Map the quadrature points of one face and invert the map
SUBROUTINE CheckFacePoints(geometry, xij, localFaceNumber, label)
  CLASS(AbstractFE_), INTENT(INOUT) :: geometry
  REAL(DFP), INTENT(IN) :: xij(:, :)
  INTEGER(I4B), INTENT(IN) :: localFaceNumber
  CHARACTER(*), INTENT(IN) :: label

  TYPE(ElemShapeData_) :: elemsd, work
  TYPE(QuadraturePoint_) :: quad, facetQuad, workQuad
  REAL(DFP) :: x(3, 50), xi(3, 50), ref(3, 50)
  INTEGER(I4B) :: nrow, ncol, nips, xr, xc, rr, rc

  CALL geometry%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                         localFaceNumber=localFaceNumber)
  CALL geometry%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  nips = elemsd%nips

  CALL GetInterpolation_(obj=elemsd, ans=x, val=xij, nrow=nrow, ncol=ncol)

  CALL geometry%GetLocalCoordFromGlobalCoord( &
    xij=xij, x=x(1:nrow, 1:ncol), xi=xi, nrow=xr, ncol=xc, &
    quad=workQuad, elemsd=work)

  CALL OK(xc .EQ. nips, label//": face points, ncol is nips")
  CALL GetQuadraturePoints_(obj=quad, points=ref, nrow=rr, ncol=rc)
  CALL OK(ALL(ABS(xi(1:2, 1:nips) - ref(1:2, 1:nips)) .LT. tol), &
          label//": face points recovered")
END SUBROUTINE CheckFacePoints

END PROGRAM main
