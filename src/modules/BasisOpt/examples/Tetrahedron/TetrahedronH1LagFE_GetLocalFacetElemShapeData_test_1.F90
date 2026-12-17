!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Face shapes of a quadratic tetrahedron
!
! For each of the four faces the test checks:
!
! - the face has six functions and they add up to one;
! - the vertex function of the vertex off the face is zero on the face;
! - face vertex k has the same function as cell vertex faceCon(k).
!
! The last check shows that `quad` and `facetQuad` hold the same points.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: shapes, facets
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: faceCon(3, 4), iface, k, n, off
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

faceCon = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                        baseContinuity="H1")

DO iface = 1, 4
  msg = "face "//ToString(iface)//": "
  CALL obj%Tetrahedron_GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
  CALL obj%TetrahedronH1LagFE_GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=iface)
  n = facets%nips

  CALL OK(facets%nns .EQ. 6_I4B .AND. facets%xidim .EQ. 2_I4B, &
          msg//"six functions on a 2D face")
  CALL OK(shapes%nns .EQ. 10_I4B .AND. shapes%nips .EQ. n, &
          msg//"cell data at the same points")
  CALL OK(ALL(ABS(SUM(facets%N(1:6, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          msg//"partition of unity")

  off = 10 - SUM(faceCon(1:3, iface))
  CALL OK(ALL(ABS(shapes%N(off, 1:n)) .LT. tol), &
          msg//"off-face vertex function is zero")

  isok = .TRUE.
  DO k = 1, 3
    isok = isok .AND. ALL(ABS(facets%N(k, 1:n) &
                              - shapes%N(faceCon(k, iface), 1:n)) .LT. tol)
  END DO
  CALL OK(isok, msg//"face vertex functions match the cell")
END DO

CALL obj%DEALLOCATE()
END PROGRAM main
