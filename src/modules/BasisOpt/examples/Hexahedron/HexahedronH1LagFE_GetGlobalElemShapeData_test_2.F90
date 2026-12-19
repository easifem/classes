!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Global face functions of a hexahedron follow the orientation
!
! A cubic hexahedron has four interior functions on each face. Function
! 32 + 4 (f - 1) + k belongs to local interior node k of face f. The test
! computes the shape data once without orientation and once with it. Only
! the face orientation is set, so the edges keep their order.
!
! - Face 2 is rotated: its global DOFs 1 to 4 sit at the local nodes 2,
!   3, 4 and 1.
! - Face 5 is transposed: its global DOFs sit at the local nodes 1, 4, 3
!   and 2.
! - All other functions stay unchanged.
!
! The test checks N, dNdXi and dNdXt.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(BasisOpt_) :: obj, geo
TYPE(ElemShapeData_) :: shapes, geoShapes, turned
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: xij(3, 8)
INTEGER(I4B) :: faceOrient(3, 6), indx(64), nrow, ncol, n, ii

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])
CALL geo%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])

! A skewed cell
CALL obj%GetRefElemCoord(ans=xij, nrow=nrow, ncol=ncol)
xij(1, :) = xij(1, :) + 0.2_DFP * xij(2, :)
xij(3, 7) = xij(3, 7) + 0.3_DFP

CALL obj%Hexahedron_GetQuadraturePoints(quad)
CALL geo%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=geoShapes, &
                                                 quad=quad)

CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
CALL obj%HexahedronH1LagFE_GetGlobalElemShapeData( &
  xij=xij, elemsd=shapes, geoelemsd=geoShapes)

faceOrient = 1
faceOrient(:, 2) = [-1, 1, -1]
faceOrient(:, 5) = [1, 1, -1]
CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=6_I4B)
CALL obj%HexahedronH1LagFE_GetLocalElemShapeData(elemsd=turned, quad=quad)
CALL obj%HexahedronH1LagFE_GetGlobalElemShapeData( &
  xij=xij, elemsd=turned, geoelemsd=geoShapes)

! Local function of each global function
indx = [(ii, ii=1, 64)]
indx(37:40) = 36 + [2, 3, 4, 1]
indx(49:52) = 48 + [1, 4, 3, 2]
n = shapes%nips

CALL OK(shapes%nns .EQ. 64_I4B, "64 functions")
CALL OK(ALL(ABS(turned%N(1:64, 1:n) - shapes%N(indx, 1:n)) .LT. tol), &
        "N follows the face orientation")
CALL OK(ALL(ABS(turned%dNdXi(1:64, 1:3, 1:n) &
                - shapes%dNdXi(indx, 1:3, 1:n)) .LT. tol), &
        "dNdXi follows the face orientation")
CALL OK(ALL(ABS(turned%dNdXt(1:64, 1:3, 1:n) &
                - shapes%dNdXt(indx, 1:3, 1:n)) .LT. tol), &
        "dNdXt follows the face orientation")

CALL obj%DEALLOCATE()
CALL geo%DEALLOCATE()
END PROGRAM main
