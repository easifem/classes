!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Quadrature points on the faces of a tetrahedron element
!
! GetFacetQuadraturePoints returns the points of one face twice: on the
! reference triangle (facetQuad) and in the cell coordinates (quad).
! Each face is the image of the reference triangle, so all points of a
! face lie in the plane of its three vertices. The faces are
! [1, 3, 2], [1, 2, 4], [1, 4, 3] and [2, 3, 4].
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
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: faces(3, 4) = RESHAPE( &
                           [1, 3, 2, 1, 2, 4, 1, 4, 3, 2, 3, 4], [3, 4])
TYPE(FE_), POINTER :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: coord(3, 8), normal(3), p1(3), u(3), v(3)
INTEGER(I4B) :: n, nrow, ncol, iface, ii
LOGICAL :: onPlane

obj => NewFE(order=1_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[4_I4B])
CALL obj%opt%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)

DO iface = 1, 4
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=iface)
  n = GetTotalQuadraturePoints(quad)
  p1 = coord(:, faces(1, iface))
  u = coord(:, faces(2, iface)) - p1
  v = coord(:, faces(3, iface)) - p1
  normal = [u(2) * v(3) - u(3) * v(2), u(3) * v(1) - u(1) * v(3), &
            u(1) * v(2) - u(2) * v(1)]
  onPlane = .TRUE.
  DO ii = 1, n
    onPlane = onPlane .AND. &
              ABS(DOT_PRODUCT(normal, quad%points(1:3, ii) - p1)) .LT. tol
  END DO
  CALL OK(n .EQ. GetTotalQuadraturePoints(facetQuad) .AND. n .GT. 0, &
          "Face points in both forms")
  CALL OK(quad%txi .EQ. 3_I4B .AND. facetQuad%txi .EQ. 2_I4B, &
          "Cell and face coordinates")
  CALL OK(onPlane, "Points lie on the face")
  CALL OK(ALL(ABS(quad%points(4, 1:n) - facetQuad%points(3, 1:n)) .LT. tol), &
          "Weights of the reference triangle")
END DO

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
