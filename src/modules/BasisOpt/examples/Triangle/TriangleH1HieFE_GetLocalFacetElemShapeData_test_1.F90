!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: The hierarchical facet functions of a triangle follow the
!   orientation of the edge, like the cell functions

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

CALL e%SetQuietMode(math%yes)

! Test 1: positive orientation
CALL CheckFacets(orient=1_I4B, msg="orientation +1")

! Test 2: negative orientation flips the sign of the cubic mode
CALL CheckFacets(orient=-1_I4B, msg="orientation -1")

CONTAINS

! Compares the facet functions with the cell functions on each edge.
! The cell functions are 3 vertices, then 2 modes for each edge, then
! 1 cell mode.
SUBROUTINE CheckFacets(orient, msg)
  INTEGER(I4B), INTENT(IN) :: orient
  CHARACTER(*), INTENT(IN) :: msg

  INTEGER(I4B), PARAMETER :: con(4, 3) = RESHAPE( &
                             [1, 2, 4, 5, 2, 3, 6, 7, 3, 1, 8, 9], [4, 3])
  CHARACTER(1), PARAMETER :: label(3) = ["1", "2", "3"]
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes, facets
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: coord(3, 8), tangent(2), err
  INTEGER(I4B) :: iface, n, ii, jj, nrow, ncol, faceOrient(3, 3)

  faceOrient = 1_I4B
  faceOrient(1, 1:3) = orient

  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Hierarchy", &
                    cellOrder=[3_I4B], tcell=2_I4B, &
                    cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                    faceOrder=RESHAPE([3_I4B], [1, 1]), &
                    faceOrient=faceOrient, tface=3_I4B, &
                    ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])
  CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)

  DO iface = 1, 3
    CALL obj%Triangle_GetFacetQuadraturePoints( &
      quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%TriangleH1HieFE_GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    n = facets%nips

    CALL OK(facets%nns .EQ. 4_I4B, &
            msg//": four functions on edge "//label(iface))
    CALL OK(ALL(ABS(facets%N(1:4, 1:n) &
                    - shapes%N(con(1:4, iface), 1:n)) .LT. tol), &
            msg//": facet and cell values agree on edge "//label(iface))

    ! The edge goes from -1 to 1, so its tangent is half of the edge
    tangent = 0.5_DFP * (coord(1:2, con(2, iface)) &
                         - coord(1:2, con(1, iface)))
    err = 0.0_DFP
    DO ii = 1, 4
      jj = con(ii, iface)
      err = MAX(err, MAXVAL(ABS( &
                            facets%dNdXi(ii, 1, 1:n) &
                            - tangent(1) * shapes%dNdXi(jj, 1, 1:n) &
                            - tangent(2) * shapes%dNdXi(jj, 2, 1:n))))
    END DO
    CALL OK(err .LT. tol, &
            msg//": facet and cell derivatives agree on edge "//label(iface))
  END DO

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckFacets

END PROGRAM main
