!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the quadrature point on an end of a line
!
! A face of a line is a vertex. Line_GetFacetQuadraturePoints returns
! one point of weight 1: column localFaceNumber of refelemCoord in
! quad, and the coordinate 0 in facetQuad.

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

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: both ends of the segment [-1, 4], with an order
BLOCK
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: xij(1, 2)
  INTEGER(I4B) :: iface

  xij(1, :) = [-1.0_DFP, 4.0_DFP]
  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], &
                    order=[5, 5, 5], topoType=elemopt%line, nsd=1, &
                    xidim=1, refelemCoord=xij)

  DO iface = 1, 2
    CALL obj%Line_GetFacetQuadraturePoints(quad=quad, &
                                           facetQuad=facetQuad, &
                                           localFaceNumber=iface)
    CALL OK(quad%nrow .EQ. 2 .AND. quad%ncol .EQ. 1 .AND. &
            facetQuad%nrow .EQ. 2 .AND. facetQuad%ncol .EQ. 1, &
            "LineFacet: one point")
    CALL OK(quad%txi .EQ. 1 .AND. facetQuad%txi .EQ. 1, "LineFacet: txi")
    CALL OK(ABS(quad%points(1, 1) - xij(1, iface)) .LT. tol, &
            "LineFacet: coordinate of the vertex")
    CALL OK(ABS(quad%points(2, 1) - 1.0_DFP) .LT. tol, &
            "LineFacet: weight")
    CALL OK(ABS(facetQuad%points(1, 1)) .LT. tol .AND. &
            ABS(facetQuad%points(2, 1) - 1.0_DFP) .LT. tol, &
            "LineFacet: facetQuad")
  END DO
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a line in the plane, with old points in quad
BLOCK
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: xij(2, 2)

  xij(:, 1) = [0.0_DFP, 1.0_DFP]
  xij(:, 2) = [2.0_DFP, 3.0_DFP]
  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], &
                    nips=[3, 3, 3], topoType=elemopt%line, nsd=2, &
                    xidim=2, refelemCoord=xij)

  ALLOCATE (quad%points(2, 3))
  quad%points = -9.0_DFP
  CALL obj%Line_GetFacetQuadraturePoints(quad=quad, &
                                         facetQuad=facetQuad, &
                                         localFaceNumber=2)
  CALL OK(quad%nrow .EQ. 3 .AND. quad%ncol .EQ. 1 .AND. &
          quad%txi .EQ. 2, &
          "LineFacet: xidim 2, size")
  CALL OK(ALL(ABS(quad%points(1:3, 1) - [2.0_DFP, 3.0_DFP, 1.0_DFP]) &
              .LT. tol), "LineFacet: xidim 2, point and weight")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
