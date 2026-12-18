!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Quadrature points on the faces of a hexahedron element
!
! GetFacetQuadraturePoints returns the points of one face twice: on the
! reference quadrangle (facetQuad) and in the cell coordinates (quad).
! The reference hexahedron is the biunit cube. Its faces, in the mesh
! order, lie on z = -1, z = 1, x = -1, x = 1, y = -1 and y = 1. The
! weights are those of the biunit square; they add up to 4.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: fixedDir(6) = [3, 3, 1, 1, 2, 2]
REAL(DFP), PARAMETER :: fixedVal(6) = [-1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                       1.0_DFP, -1.0_DFP, 1.0_DFP]
TYPE(FE_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: n, iface

CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  ipType=TypeInterpolationOpt%Equidistance, order=1_I4B, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[4_I4B])

DO iface = 1, 6
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=iface)
  n = GetTotalQuadraturePoints(quad)
  CALL OK(n .EQ. GetTotalQuadraturePoints(facetQuad) .AND. n .GT. 0, &
          "Face points in both forms")
  CALL OK(quad%txi .EQ. 3_I4B .AND. facetQuad%txi .EQ. 2_I4B, &
          "Cell and face coordinates")
  CALL OK(ALL(ABS(quad%points(fixedDir(iface), 1:n) - fixedVal(iface)) &
              .LT. tol), "Points lie on the face")
  CALL OK(ALL(ABS(quad%points(4, 1:n) - facetQuad%points(3, 1:n)) .LT. tol) &
          .AND. ABS(SUM(facetQuad%points(3, 1:n)) - 4.0_DFP) .LT. tol, &
          "Weights of the biunit square")
END DO

CALL obj%DEALLOCATE()
END PROGRAM main
