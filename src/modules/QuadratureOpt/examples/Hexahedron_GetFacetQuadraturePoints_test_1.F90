!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Get the quadrature points on a face of a hexahedron
!
! Hexahedron_GetFacetQuadraturePoints builds a quadrangle rule in
! facetQuad and maps it onto face localFaceNumber of the hexahedron.
! On the biunit cube the faces are
!
! - face 1, vertices [1, 4, 3, 2], on z = -1;
! - face 2, vertices [5, 6, 7, 8], on z = 1;
! - face 3, vertices [1, 5, 8, 4], on x = -1;
! - face 4, vertices [2, 3, 7, 6], on x = 1;
! - face 5, vertices [1, 2, 6, 5], on y = -1;
! - face 6, vertices [3, 4, 8, 7], on y = 1.
!
! Vertex k of the face is the image of vertex k of the reference
! quadrangle. On face 1 the point (s, t) goes to (t, s, -1).
!
! Face direction 1 runs from face vertex 1 to 2, direction 2 from 1 to
! 4. Each takes the number of points of its cell direction. With nips
! 2, 3 and 4 in x, y and z, face 1 (y, x) has 3 * 2 points, face 3
! (z, y) has 4 * 3 points and face 5 (x, z) has 2 * 4 points.
!
! With refelemDomain "U" the face rule lies on the unit square, and on
! face 2 of the unit cube the point (s, t) goes to (s, t, 1).

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: gl = ipopt%GaussLegendre
! For each face: the fixed coordinate and its value
INTEGER(I4B), PARAMETER :: fixedDir(6) = [3, 3, 1, 1, 2, 2]
REAL(DFP), PARAMETER :: fixedVal(6) = [-1.0_DFP, 1.0_DFP, -1.0_DFP, &
                                       1.0_DFP, -1.0_DFP, 1.0_DFP]
TYPE(QuadratureOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: n, iface
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

! Test 1: biunit cube, every face lies on its plane
CALL obj%Initiate(isHomogeneous=math%yes, quadratureType=[gl], &
                  order=[3], topoType=elemopt%hexahedron, nsd=3, &
                  xidim=3, refelemDomain="B")

isok = .TRUE.
DO iface = 1, 6
  CALL obj%Hexahedron_GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
  n = SIZE(quad%points, 2)
  isok = isok .AND. (n .EQ. SIZE(facetQuad%points, 2)) .AND. (n .GT. 0)
  isok = isok .AND. ALL(ABS(quad%points(fixedDir(iface), 1:n) &
                            - fixedVal(iface)) .LT. tol)
  isok = isok .AND. ALL(ABS(quad%points(1:3, 1:n)) .LE. 1.0_DFP + tol)
  isok = isok .AND. ALL(ABS(quad%points(4, 1:n) &
                            - facetQuad%points(3, 1:n)) .LT. tol)
END DO
CALL OK(isok, "HexFacet: points on the face planes, reference weights")
CALL OK(quad%txi .EQ. 3 .AND. facetQuad%txi .EQ. 2, "HexFacet: txi")
CALL OK(SIZE(quad%points, 1) .EQ. 4 .AND. SIZE(facetQuad%points, 1) .EQ. 3, &
        "HexFacet: rows")
CALL OK(ABS(SUM(facetQuad%points(3, 1:n)) - 4.0_DFP) .LT. tol, &
        "HexFacet: weights add up to 4")

! Test 2: face 1 maps (s, t) to (t, s, -1)
CALL obj%Hexahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=1)
n = SIZE(quad%points, 2)
CALL OK(ALL(ABS(quad%points(1, 1:n) - facetQuad%points(2, 1:n)) .LT. tol) &
        .AND. ALL(ABS(quad%points(2, 1:n) - facetQuad%points(1, 1:n)) &
                  .LT. tol), "HexFacet: face 1, (s, t) -> (t, s, -1)")
CALL obj%DEALLOCATE()

! Test 3: one number of points per direction
CALL obj%Initiate(isHomogeneous=math%no, quadratureType=[gl, gl, gl], &
                  nips=[2, 3, 4], topoType=elemopt%hexahedron, nsd=3, &
                  xidim=3, refelemDomain="B")
CALL obj%Hexahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=1)
CALL OK(SIZE(quad%points, 2) .EQ. 6, "HexFacet: face 1 has 3 * 2 points")
CALL OK(COUNT(ABS(quad%points(1, :) - quad%points(1, 1)) .LT. tol) .EQ. 3, &
        "HexFacet: face 1 has 2 values of x")
CALL obj%Hexahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=3)
CALL OK(SIZE(quad%points, 2) .EQ. 12, "HexFacet: face 3 has 4 * 3 points")
CALL obj%Hexahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=5)
CALL OK(SIZE(quad%points, 2) .EQ. 8, "HexFacet: face 5 has 2 * 4 points")
CALL obj%DEALLOCATE()

! Test 4: unit cube, face 2 maps (s, t) to (s, t, 1)
CALL obj%Initiate(isHomogeneous=math%yes, quadratureType=[gl], &
                  order=[3], topoType=elemopt%hexahedron, nsd=3, &
                  xidim=3, refelemDomain="U")
CALL obj%Hexahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=2)
n = SIZE(quad%points, 2)
CALL OK(ALL(facetQuad%points(1:2, 1:n) .GE. -tol .AND. &
            facetQuad%points(1:2, 1:n) .LE. 1.0_DFP + tol), &
        "HexFacet: unit square points")
CALL OK(ABS(SUM(facetQuad%points(3, 1:n)) - 1.0_DFP) .LT. tol, &
        "HexFacet: unit square weights add up to 1")
CALL OK(ALL(ABS(quad%points(1:2, 1:n) - facetQuad%points(1:2, 1:n)) &
            .LT. tol) .AND. &
        ALL(ABS(quad%points(3, 1:n) - 1.0_DFP) .LT. tol), &
        "HexFacet: unit cube, face 2, (s, t) -> (s, t, 1)")
CALL obj%DEALLOCATE()

END PROGRAM main
