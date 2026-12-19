!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of HexahedronH1DGLagrangeFE_
!
! A cubic hexahedron has 64 nodes: 8 vertices, 2 on each edge, 4 inside
! each face and 8 inside the cell. Edges 1, 5 and 12 get the orientation
! -1. Each face gets another orientation, and none is the identity.
!
! - Test 1: the pointer constructor allocates the element, and Initiate
!   gives the cubic DOF count.
! - Test 2: the DG element ignores the orientation. The connectivity and
!   the shape functions stay the same.
! - Test 3: the continuous element HexahedronH1LagrangeFE_ with the same
!   orientation reverses the nodes of the three edges and reorders the
!   nodes of all six faces. Its global shape functions are in the same
!   new order. This shows that Test 2 can detect a change.
!
! Changes:
!
! - 2026-12-19: uses an initiated cubic element and compares it with the
!   continuous element.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1DGLagrangeFE_Class, ONLY: HexahedronH1DGLagrangeFEPointer
USE HexahedronH1DGLagrangeFE_Class, ONLY: HexahedronH1DGLagrangeFE_
USE HexahedronH1LagrangeFE_Class, ONLY: HexahedronH1LagrangeFE_
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! Global numbers of the vertices of each face, in six of the eight
! orientations of a quadrangle; [1, 2, 3, 4] would be the identity
INTEGER(I4B), PARAMETER :: gnum(4, 6) = RESHAPE( &
                           [2, 3, 4, 1, 3, 4, 1, 2, 4, 1, 2, 3, &
                            1, 4, 3, 2, 4, 3, 2, 1, 2, 1, 4, 3], [4, 6])
INTEGER(I4B), PARAMETER :: edgeOrient(12) = [-1, 1, 1, 1, -1, 1, 1, 1, &
                                             1, 1, 1, -1]
TYPE(HexahedronH1DGLagrangeFE_), POINTER :: dgFE
TYPE(HexahedronH1LagrangeFE_) :: cgFE, geo
TYPE(ElemShapeData_) :: shapes, geoShapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP), ALLOCATABLE :: old(:, :)
REAL(DFP) :: xij(3, 8)
INTEGER(I4B) :: ids(64), nptrs(64), faceOrient(3, 6), sorted(4), ii
LOGICAL :: isSame

CALL e%SetQuietMode(math%yes)

ids = [(ii, ii=1, 64)]
DO ii = 1, 6
  CALL FaceShapeMetaData_Quadrangle(face=gnum(:, ii), sorted_face=sorted, &
                                    faceOrient=faceOrient(:, ii))
END DO

! The geometry is a trilinear unit cube
xij = RESHAPE([0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, &
               0, 0, 1, 1, 0, 1, 1, 1, 1, 0, 1, 1], [3, 8])
CALL InitiateFE(geo, 1_I4B)

! Test 1: pointer constructor and cubic DOF count
dgFE => HexahedronH1DGLagrangeFEPointer()
CALL OK(ASSOCIATED(dgFE), "HexahedronH1DGLagrangeFEPointer allocates")
CALL OK(.NOT. dgFE%isInit, "element is not initiated")
CALL InitiateFE(dgFE, 3_I4B)
CALL OK(dgFE%opt%GetTotalDOF() .EQ. 64_I4B, "cubic DOF count")

! Test 2: the DG element ignores the orientation
CALL Orient(dgFE, isSame)
CALL OK(ALL(nptrs .EQ. ids), "DG: connectivity unchanged")
CALL OK(isSame, "DG: shape functions unchanged")

! Test 3: the continuous element reorders the edge and face nodes
BLOCK
  INTEGER(I4B) :: iedge, iface, n1
  LOGICAL :: isok
  CALL InitiateFE(cgFE, 3_I4B)
  CALL Orient(cgFE, isSame)
  CALL OK(.NOT. isSame, "CG: shape functions change")
  isok = ALL(ABS(shapes%N(nptrs, 1:shapes%nips) - old) .LT. tol)
  CALL OK(isok, "CG: shape functions and nodes have the same order")
  isok = ALL(nptrs(1:8) .EQ. ids(1:8)) .AND. ALL(nptrs(57:64) .EQ. ids(57:64))
  CALL OK(isok, "CG: vertex and cell nodes unchanged")
  isok = .TRUE.
  DO iedge = 1, 12
    n1 = 8 + 2 * (iedge - 1)
    IF (edgeOrient(iedge) .EQ. -1) THEN
      isok = isok .AND. ALL(nptrs(n1 + 1:n1 + 2) .EQ. ids([n1 + 2, n1 + 1]))
    ELSE
      isok = isok .AND. ALL(nptrs(n1 + 1:n1 + 2) .EQ. ids(n1 + 1:n1 + 2))
    END IF
  END DO
  CALL OK(isok, "CG: edges 1, 5 and 12 reversed")
  isok = .TRUE.
  DO iface = 1, 6
    n1 = 32 + 4 * (iface - 1)
    isok = isok .AND. ANY(nptrs(n1 + 1:n1 + 4) .NE. ids(n1 + 1:n1 + 4))
    DO ii = n1 + 1, n1 + 4
      isok = isok .AND. ANY(nptrs(n1 + 1:n1 + 4) .EQ. ii)
    END DO
  END DO
  CALL OK(isok, "CG: nodes of each face reordered")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)
CALL cgFE%DEALLOCATE()
CALL geo%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateFE(fe, order)
  CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: fe
  INTEGER(I4B), INTENT(IN) :: order
  CALL fe%Initiate( &
    elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, baseContinuity="H1", &
    baseInterpolation="Lagrange", order=order, &
    ipType=TypeInterpolationOpt%Equidistance, &
    quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
    quadratureOrder=[6_I4B])
END SUBROUTINE InitiateFE

! Sets the orientation of fe. Then nptrs is the connectivity after
! FixOrientOfNptrs. The shape functions before and after are in old and
! shapes; isSame tells if they are equal.
SUBROUTINE Orient(fe, isSame)
  CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: fe
  LOGICAL, INTENT(OUT) :: isSame
  INTEGER(I4B) :: nips

  CALL fe%GetQuadraturePoints(quad)
  CALL GetShapes(fe)
  nips = shapes%nips
  old = shapes%N(1:64, 1:nips)

  CALL fe%SetOrientation(cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                         faceOrient=faceOrient, edgeOrient=edgeOrient, &
                         tCell=3_I4B, tFace=6_I4B, tEdge=12_I4B)
  nptrs = ids
  CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
  CALL GetShapes(fe)
  isSame = ALL(ABS(shapes%N(1:64, 1:nips) - old) .LT. tol)
END SUBROUTINE Orient

! The Lagrange functions follow the orientation only in the global data
SUBROUTINE GetShapes(fe)
  CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: fe
  CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                 geoelemsd=geoShapes)
END SUBROUTINE GetShapes

END PROGRAM main
