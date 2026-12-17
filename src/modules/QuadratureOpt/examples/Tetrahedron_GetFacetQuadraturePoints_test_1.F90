!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get the quadrature points on a face of a tetrahedron
!
! Tetrahedron_GetFacetQuadraturePoints builds a triangle rule in
! facetQuad and maps it onto face localFaceNumber of the tetrahedron.
! On the unit tetrahedron the faces are
!
! - face 1, vertices [1, 3, 2], on z = 0;
! - face 2, vertices [1, 2, 4], on y = 0;
! - face 3, vertices [1, 4, 3], on x = 0;
! - face 4, vertices [2, 3, 4], on x + y + z = 1.
!
! With refelemDomain "U" the reference triangle is (0,0), (1,0), (0,1).
! A point (s, t) of it goes to (1 - s - t) X1 + s X2 + t X3, where Xk is
! vertex k of the face. On face 1 that is (t, s, 0).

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
REAL(DFP) :: xij(3, 4)
TYPE(QuadratureOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], order=[3], &
                  topoType=elemopt%tetrahedron, nsd=3, xidim=3, &
                  refelemDomain="U", refelemCoord=xij)

! Test 1: face 1 lies on z = 0 and maps (s, t) to (t, s, 0)
CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=1)
n = SIZE(quad%points, 2)
CALL OK(quad%txi .EQ. 3 .AND. facetQuad%txi .EQ. 2, "TetFacet: txi")
CALL OK(SIZE(quad%points, 1) .EQ. 4 .AND. SIZE(facetQuad%points, 1) .EQ. 3, &
        "TetFacet: rows")
CALL OK(n .EQ. SIZE(facetQuad%points, 2) .AND. n .GT. 0, "TetFacet: count")
CALL OK(ALL(ABS(quad%points(3, 1:n)) .LT. tol), "TetFacet: face 1, z = 0")
CALL OK(ALL(ABS(quad%points(1, 1:n) - facetQuad%points(2, 1:n)) .LT. tol) &
        .AND. ALL(ABS(quad%points(2, 1:n) - facetQuad%points(1, 1:n)) &
                  .LT. tol), "TetFacet: face 1, (s, t) -> (t, s, 0)")
CALL OK(ALL(ABS(quad%points(4, 1:n) - facetQuad%points(3, 1:n)) .LT. tol), &
        "TetFacet: weights of the reference triangle")
CALL OK(ABS(SUM(facetQuad%points(3, 1:n)) - 0.5_DFP) .LT. tol, &
        "TetFacet: weights add up to 1/2")

! Test 2: faces 2 and 3 lie on y = 0 and x = 0
CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=2)
CALL OK(ALL(ABS(quad%points(2, 1:n)) .LT. tol), "TetFacet: face 2, y = 0")
CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=3)
CALL OK(ALL(ABS(quad%points(1, 1:n)) .LT. tol), "TetFacet: face 3, x = 0")

! Test 3: face 4 lies on x + y + z = 1, inside the face
CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
  quad=quad, facetQuad=facetQuad, localFaceNumber=4)
CALL OK(ALL(ABS(SUM(quad%points(1:3, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
        "TetFacet: face 4, x + y + z = 1")
CALL OK(ALL(quad%points(1:3, 1:n) .GE. -tol), "TetFacet: face 4, inside")

CALL obj%DEALLOCATE()
END PROGRAM main
