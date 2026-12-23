!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Shape data on the reference tetrahedron and on its faces
!
! The cell, faces and edges have different orders. The face orders go up
! to 6, so the faces have up to ten interior functions.
!
! - Test 1: the vertex functions add up to 1 and their gradients to 0. The
!   weights add up to the volume of the reference tetrahedron.
! - Test 2: the gradients agree with central differences of the functions.
! - Test 3: on each face, every function of `facetElemsd` is the trace of
!   its cell function, with the same tangential derivatives. All other
!   cell functions vanish there. The test uses all 24 numberings of the
!   four vertices; they give all six orientations of each face.
!
! Changes:
!
! - 2026-12-19: checks the result of the implemented routines.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => TetrahedronH1HierarchicalFE_
USE TetrahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => TetrahedronH1HierarchicalFEPointer
USE TetrahedronInterpolationUtility, ONLY: EdgeConnectivity_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
INTEGER(I4B), PARAMETER :: cellOrder = 5_I4B
INTEGER(I4B), PARAMETER :: edgeOrder(6) = [2, 3, 5, 1, 4, 6]
INTEGER(I4B), PARAMETER :: orders(4) = [4, 6, 3, 5]
TYPE(FE_), POINTER :: obj
TYPE(ElemShapeData_) :: shapes, facets, up, down
TYPE(QuadraturePoint_) :: quad, facetQuad, shifted
REAL(DFP), ALLOCATABLE :: points(:, :)
REAL(DFP) :: corner(3, 4), side, dir(3, 2)
INTEGER(I4B) :: faceCon(3, 4), edgeCon(2, 6), g(4), edgeOrient(6), &
                faceOrder(3, 4), faceOrient(3, 4), face(3), sorted(3), &
                edgeStart(7), faceStart(5), rows(64), nns, nips, ii, jj, &
                kk, n, v1, v2, iface, i1, i2, i3, i4
LOGICAL :: isok, isTrace, isGrad, isZero, seen(0:2, -1:1, 4)
LOGICAL, ALLOCATABLE :: onFace(:)

CALL e%SetQuietMode(math%yes)

faceCon = FacetConnectivity_Tetrahedron("Hierarchy", "H1")
edgeCon = EdgeConnectivity_Tetrahedron("Hierarchy", "H1")
DO ii = 1, 4
  faceOrder(:, ii) = orders(ii)
END DO

! First DOF of each edge and face, minus one
edgeStart(1) = 4
DO ii = 1, 6
  edgeStart(ii + 1) = edgeStart(ii) + edgeOrder(ii) - 1
END DO
faceStart(1) = edgeStart(7)
DO ii = 1, 4
  faceStart(ii + 1) = faceStart(ii) + (orders(ii) - 1) * (orders(ii) - 2) / 2
END DO

obj => NewFE(order=1_I4B, nsd=3_I4B, quadratureOrder=[5_I4B])
CALL obj%SetOrder(cellOrder=[cellOrder], faceOrder=faceOrder, &
                  edgeOrder=edgeOrder)

! Corners of the reference tetrahedron; its sides along the axes have the
! same length
CALL obj%opt%GetRefElemCoord(ans=corner, nrow=ii, ncol=jj)
side = corner(1, 2) - corner(1, 1)

isTrace = .TRUE.
isGrad = .TRUE.
isZero = .TRUE.
seen = .FALSE.

DO i1 = 1, 4
  DO i2 = 1, 4
    caseLoop: DO i3 = 1, 4
      i4 = 10 - i1 - i2 - i3
      g = [i1, i2, i3, i4]
      ! skip the cases that are not a numbering
      DO ii = 1, 4
        IF (.NOT. ANY(g .EQ. ii)) CYCLE caseLoop
      END DO
      CALL CheckFaces()
      IF (i1 .EQ. 1 .AND. i2 .EQ. 2 .AND. i3 .EQ. 3) CALL CheckCell()
      IF (i1 .EQ. 3 .AND. i2 .EQ. 1 .AND. i3 .EQ. 4) CALL CheckCell()
    END DO caseLoop
  END DO
END DO

CALL OK(COUNT(seen) .EQ. 24, "six orientations of each face")
CALL OK(isTrace, "face functions are traces of cell functions")
CALL OK(isGrad, "face derivatives are the tangential ones of the cell")
CALL OK(isZero, "the other cell functions vanish on the face")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
IF (ALLOCATED(points)) DEALLOCATE (points)
IF (ALLOCATED(onFace)) DEALLOCATE (onFace)

CONTAINS

! Test 3 for the numbering g of the vertices
SUBROUTINE CheckFaces()
  DO ii = 1, 6
    edgeOrient(ii) = MERGE(1, -1, g(edgeCon(1, ii)) .LT. g(edgeCon(2, ii)))
  END DO
  faceOrient = 1
  DO ii = 1, 4
    face = g(faceCon(:, ii))
    CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                    faceOrient=faceOrient(:, ii))
    seen(faceOrient(1, ii), faceOrient(2, ii), ii) = .TRUE.
  END DO
  CALL obj%SetOrientation(edgeOrient=edgeOrient, faceOrient=faceOrient, &
                          tEdge=6_I4B, tFace=4_I4B)

  faceLoop: DO iface = 1, 4
    CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                      localFaceNumber=iface)
    CALL obj%GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    nips = facets%nips

    ! Cell function of each face function
    rows(1:3) = faceCon(:, iface)
    n = 3
    DO kk = 1, 3
      v1 = faceCon(kk, iface)
      v2 = faceCon(MOD(kk, 3) + 1, iface)
      DO ii = 1, 6
        IF (ANY(edgeCon(:, ii) .EQ. v1) .AND. &
            ANY(edgeCon(:, ii) .EQ. v2)) THEN
          DO jj = edgeStart(ii) + 1, edgeStart(ii + 1)
            n = n + 1
            rows(n) = jj
          END DO
        END IF
      END DO
    END DO
    DO jj = faceStart(iface) + 1, faceStart(iface + 1)
      n = n + 1
      rows(n) = jj
    END DO

    isTrace = isTrace .AND. n .EQ. facets%nns
    IF (.NOT. isTrace) EXIT faceLoop
    isTrace = isTrace .AND. ALL(ABS(facets%N(1:n, 1:nips) &
                                    - shapes%N(rows(1:n), 1:nips)) .LT. tol)

    ! Cell directions of face directions 1 and 2
    dir(:, 1) = (corner(:, faceCon(2, iface)) &
                 - corner(:, faceCon(1, iface))) / side
    dir(:, 2) = (corner(:, faceCon(3, iface)) &
                 - corner(:, faceCon(1, iface))) / side
    DO jj = 1, nips
      isGrad = isGrad .AND. ALL(ABS( &
               facets%dNdXi(1:n, 1:2, jj) &
               - MATMUL(shapes%dNdXi(rows(1:n), 1:3, jj), dir)) .LT. tol)
    END DO

    IF (ALLOCATED(onFace)) DEALLOCATE (onFace)
    ALLOCATE (onFace(shapes%nns))
    onFace = .FALSE.
    onFace(rows(1:n)) = .TRUE.
    DO ii = 1, shapes%nns
      IF (.NOT. onFace(ii)) isZero = isZero .AND. &
        ALL(ABS(shapes%N(ii, 1:nips)) .LT. tol)
    END DO
  END DO faceLoop
END SUBROUTINE CheckFaces

! Tests 1 and 2 at the cell quadrature points
SUBROUTINE CheckCell()
  CALL obj%GetQuadraturePoints(quad)
  CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  nns = shapes%nns
  nips = shapes%nips

  CALL OK(nns .EQ. faceStart(5) + (cellOrder - 1) * (cellOrder - 2) &
          * (cellOrder - 3) / 6, "number of functions")
  CALL OK(nips .EQ. obj%GetTotalQuadraturePoints(), "one column per point")
  CALL OK(ALL(ABS(SUM(shapes%N(1:4, 1:nips), DIM=1) - 1.0_DFP) &
              .LT. tol), "vertex functions add up to 1")
  CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:4, 1:3, 1:nips), DIM=1)) &
              .LT. tol), "vertex gradients add up to 0")
  CALL OK(ABS(SUM(shapes%ws(1:nips)) - side**3 / 6.0_DFP) .LT. tol, &
          "weights add up to the volume")

  isok = .TRUE.
  DO kk = 1, 3
    points = quad%points
    points(kk, :) = quad%points(kk, :) + h
    CALL Initiate(shifted, points=points)
    CALL obj%GetLocalElemShapeData(elemsd=up, quad=shifted)
    points(kk, :) = quad%points(kk, :) - h
    CALL Initiate(shifted, points=points)
    CALL obj%GetLocalElemShapeData(elemsd=down, quad=shifted)
    isok = isok .AND. ALL(ABS( &
           (up%N(1:nns, 1:nips) - down%N(1:nns, 1:nips)) / (2.0_DFP * h) &
           - shapes%dNdXi(1:nns, kk, 1:nips)) .LT. 1.0E-7_DFP)
  END DO
  CALL OK(isok, "gradients agree with central differences")
END SUBROUTINE CheckCell

END PROGRAM main
