!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Shape data on the reference hexahedron and on its faces
!
! The cell, faces and edges have different orders.
!
! - Test 1: the vertex functions add up to 1 and their gradients to 0. The
!   weights add up to the volume 8 of the biunit cube.
! - Test 2: the gradients agree with central differences of the functions.
! - Test 3: on each face, every function of `facetElemsd` is the trace of
!   its cell function, with the same tangential derivatives. All other
!   cell functions vanish there. The test uses 48 numberings of the eight
!   vertices; they give all eight orientations of each face.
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
USE HexahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => HexahedronH1HierarchicalFE_
USE HexahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => HexahedronH1HierarchicalFEPointer
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE QuadraturePoint_Method, ONLY: Initiate
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: h = 1.0E-5_DFP
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
INTEGER(I4B), PARAMETER :: cellOrder(3) = [4_I4B, 3_I4B, 5_I4B]
INTEGER(I4B), PARAMETER :: edgeOrder(12) = [2, 3, 4, 5, 3, 4, 1, 2, 5, 4, &
                                            3, 2]
INTEGER(I4B), PARAMETER :: faceOrder(3, 6) = RESHAPE( &
                           [4, 3, 4, 2, 5, 2, 3, 3, 3, 5, 2, 5, 3, 4, 3, &
                            4, 4, 4], [3, 6])
TYPE(FE_), POINTER :: obj
TYPE(ElemShapeData_) :: shapes, facets, up, down
TYPE(QuadraturePoint_) :: quad, facetQuad, shifted
REAL(DFP), ALLOCATABLE :: points(:, :)
REAL(DFP) :: dir(3, 2)
INTEGER(I4B) :: faceCon(4, 6), edgeCon(2, 12), g(8), edgeOrient(12), &
                faceOrient(3, 6), sorted(4), edgeStart(13), faceStart(7), &
                rows(64), nns, nips, ii, jj, kk, n, v1, v2, iface, icase
LOGICAL :: isok, isTrace, isGrad, isZero, seen(-1:1, -1:1, -1:1)
LOGICAL, ALLOCATABLE :: onFace(:)

CALL e%SetQuietMode(math%yes)

faceCon = FacetConnectivity_Hexahedron("Hierarchy", "H1")
edgeCon = EdgeConnectivity_Hexahedron("Hierarchy", "H1")

! First DOF of each edge and face, minus one
edgeStart(1) = 8
DO ii = 1, 12
  edgeStart(ii + 1) = edgeStart(ii) + edgeOrder(ii) - 1
END DO
faceStart(1) = edgeStart(13)
DO ii = 1, 6
  faceStart(ii + 1) = faceStart(ii) &
                      + (faceOrder(1, ii) - 1) * (faceOrder(2, ii) - 1)
END DO

obj => NewFE(order=1_I4B, nsd=3_I4B, quadratureOrder=[5_I4B])
CALL obj%SetOrder(cellOrder=cellOrder, faceOrder=faceOrder, &
                  edgeOrder=edgeOrder)

isTrace = .TRUE.
isGrad = .TRUE.
isZero = .TRUE.
seen = .FALSE.

DO icase = 1, 48
  CALL GetNumbering(icase, g)
  DO ii = 1, 12
    edgeOrient(ii) = MERGE(1, -1, g(edgeCon(1, ii)) .LT. g(edgeCon(2, ii)))
  END DO
  DO ii = 1, 6
    CALL FaceShapeMetaData_Quadrangle( &
      face=g(faceCon(:, ii)), sorted_face=sorted, &
      faceOrient=faceOrient(:, ii))
    seen(faceOrient(1, ii), faceOrient(2, ii), faceOrient(3, ii)) = .TRUE.
  END DO
  CALL obj%SetOrientation(edgeOrient=edgeOrient, faceOrient=faceOrient, &
                          tEdge=12_I4B, tFace=6_I4B)

  IF (icase .EQ. 1 .OR. icase .EQ. 30) CALL CheckCell()

  faceLoop: DO iface = 1, 6
    CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                      localFaceNumber=iface)
    CALL obj%GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    nips = facets%nips

    ! Cell function of each face function
    rows(1:4) = faceCon(:, iface)
    n = 4
    DO kk = 1, 4
      v1 = faceCon(kk, iface)
      v2 = faceCon(MOD(kk, 4) + 1, iface)
      DO ii = 1, 12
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
    dir(:, 1) = 0.5_DFP * (corner(:, faceCon(2, iface)) &
                           - corner(:, faceCon(1, iface)))
    dir(:, 2) = 0.5_DFP * (corner(:, faceCon(4, iface)) &
                           - corner(:, faceCon(1, iface)))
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
END DO

CALL OK(COUNT(seen) .EQ. 8, "eight face orientations")
CALL OK(isTrace, "face functions are traces of cell functions")
CALL OK(isGrad, "face derivatives are the tangential ones of the cell")
CALL OK(isZero, "the other cell functions vanish on the face")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)

CONTAINS

! Tests 1 and 2 at the cell quadrature points
SUBROUTINE CheckCell()
  CALL obj%GetQuadraturePoints(quad)
  CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  nns = shapes%nns
  nips = shapes%nips

  CALL OK(nns .EQ. faceStart(7) + PRODUCT(cellOrder - 1), &
          "number of functions")
  CALL OK(nips .EQ. obj%GetTotalQuadraturePoints(), "one column per point")
  CALL OK(ALL(ABS(SUM(shapes%N(1:8, 1:nips), DIM=1) - 1.0_DFP) &
              .LT. tol), "vertex functions add up to 1")
  CALL OK(ALL(ABS(SUM(shapes%dNdXi(1:8, 1:3, 1:nips), DIM=1)) &
              .LT. tol), "vertex gradients add up to 0")
  CALL OK(ABS(SUM(shapes%ws(1:nips)) - 8.0_DFP) .LT. tol, &
          "weights add up to the volume 8")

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

! Number of each vertex when the cell is seen after one of the 48
! rotations and reflections of the cube
PURE SUBROUTINE GetNumbering(icase, g)
  INTEGER(I4B), INTENT(IN) :: icase
  INTEGER(I4B), INTENT(OUT) :: g(8)
  INTEGER(I4B), PARAMETER :: axes(3, 6) = RESHAPE([1, 2, 3, 1, 3, 2, &
                             2, 1, 3, 2, 3, 1, 3, 1, 2, 3, 2, 1], [3, 6])
  INTEGER(I4B) :: ia, is, ii, jj
  REAL(DFP) :: x(3)

  ia = (icase - 1) / 8 + 1
  is = MOD(icase - 1, 8)
  DO ii = 1, 8
    x = corner(axes(:, ia), ii)
    DO jj = 1, 3
      IF (BTEST(is, jj - 1)) x(jj) = -x(jj)
    END DO
    DO jj = 1, 8
      IF (ALL(ABS(corner(:, jj) - x) .LT. 0.5_DFP)) g(ii) = jj
    END DO
  END DO
END SUBROUTINE GetNumbering

END PROGRAM main
