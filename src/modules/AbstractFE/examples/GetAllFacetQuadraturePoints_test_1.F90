!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the quadrature points on every facet of a triangle
!
! GetAllFacetQuadraturePoints calls GetFacetQuadraturePoints for each
! facet. Entry i of quad and facetQuad belongs to local facet i. tsize
! returns the number of facets, three for a triangle.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(QuadraturePoint_) :: quad(3), facetQuad(3)
TYPE(QuadraturePoint_) :: quad1, facetQuad1
INTEGER(I4B) :: tsize, iface
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

CALL obj%GetAllFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                     tsize=tsize)

! Test 1: one entry per facet
BLOCK
  CALL OK(tsize .EQ. 3_I4B, "triangle has three facets")
END BLOCK

! Test 2: entry i equals the result of GetFacetQuadraturePoints for i
BLOCK
  LOGICAL :: isok
  isok = .TRUE.
  faces: DO iface = 1, tsize
    CALL obj%GetFacetQuadraturePoints(quad=quad1, facetQuad=facetQuad1, &
                                      localFaceNumber=iface)
    isok = ALL(SHAPE(quad(iface)%points) .EQ. SHAPE(quad1%points)) .AND. &
           ALL(SHAPE(facetQuad(iface)%points) .EQ. &
               SHAPE(facetQuad1%points))
    IF (.NOT. isok) EXIT faces
    isok = ALL(ABS(quad(iface)%points - quad1%points) .LT. tol) .AND. &
           ALL(ABS(facetQuad(iface)%points - facetQuad1%points) .LT. tol)
    IF (.NOT. isok) EXIT faces
  END DO faces
  CALL OK(isok, "entries match GetFacetQuadraturePoints")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
