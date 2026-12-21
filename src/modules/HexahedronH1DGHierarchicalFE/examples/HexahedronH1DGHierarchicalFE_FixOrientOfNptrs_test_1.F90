!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of
!   HexahedronH1DGHierarchicalFE_
!
! A cubic hexahedron has 64 functions: 8 for the vertices, 2 for each
! edge, 4 for each face and 8 for the cell. Edges 1, 5 and 12 get the
! orientation -1. Each face gets another orientation, and none is the
! identity.
!
! - Test 1: the pointer constructor allocates the element, and SetOrder
!   gives the cubic DOF count.
! - Test 2: the DG element ignores the orientation. The connectivity and
!   the shape functions stay the same.
! - Test 3: the shape functions of the continuous element
!   HexahedronH1HierarchicalFE_ follow the same orientation. The second
!   function of the three edges changes its sign, and some functions of
!   each face change. This shows that Test 2 can detect a change. The
!   connectivity stays the same, also in the continuous element.
!
! Changes:
!
! - 2026-12-19: uses an initiated cubic element and compares it with the
!   continuous element.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1DGHierarchicalFE_Class, ONLY: &
  HexahedronH1DGHierarchicalFEPointer
USE HexahedronH1DGHierarchicalFE_Class, ONLY: HexahedronH1DGHierarchicalFE_
USE HexahedronH1HierarchicalFE_Class, ONLY: HexahedronH1HierarchicalFE_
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
TYPE(HexahedronH1DGHierarchicalFE_), POINTER :: dgFE
TYPE(HexahedronH1HierarchicalFE_) :: cgFE
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP), ALLOCATABLE :: old(:, :)
INTEGER(I4B) :: ids(64), nptrs(64), faceOrient(3, 6), sorted(4), ii
LOGICAL :: isSame

CALL e%SetQuietMode(math%yes)

ids = [(ii, ii=1, 64)]
DO ii = 1, 6
  CALL FaceShapeMetaData_Quadrangle(face=gnum(:, ii), sorted_face=sorted, &
                                    faceOrient=faceOrient(:, ii))
END DO

! Test 1: pointer constructor and cubic DOF count
dgFE => HexahedronH1DGHierarchicalFEPointer()
CALL OK(ASSOCIATED(dgFE), "HexahedronH1DGHierarchicalFEPointer allocates")
CALL OK(.NOT. dgFE%isInit, "element is not initiated")
CALL InitiateFE(dgFE)
CALL OK(dgFE%opt%GetTotalDOF() .EQ. 64_I4B, "cubic DOF count")

! Test 2: the DG element ignores the orientation
CALL Orient(dgFE, isSame)
CALL OK(ALL(nptrs .EQ. ids), "DG: connectivity unchanged")
CALL OK(isSame, "DG: shape functions unchanged")

! Test 3: the shape functions of the continuous element change
BLOCK
  INTEGER(I4B) :: iedge, iface, n1, nips
  LOGICAL :: isok
  CALL InitiateFE(cgFE)
  CALL Orient(cgFE, isSame)
  nips = shapes%nips
  CALL OK(.NOT. isSame, "CG: shape functions change")
  CALL OK(ALL(nptrs .EQ. ids), "CG: connectivity unchanged")
  isok = .TRUE.
  DO iedge = 1, 12
    n1 = 8 + 2 * (iedge - 1)
    isok = isok .AND. ALL(ABS(shapes%N(n1 + 1, 1:nips) &
                              - old(n1 + 1, 1:nips)) .LT. tol)
    isok = isok .AND. ALL(ABS(shapes%N(n1 + 2, 1:nips) &
                              - edgeOrient(iedge) * old(n1 + 2, 1:nips)) &
                          .LT. tol)
  END DO
  CALL OK(isok, "CG: edges 1, 5 and 12 change the sign of odd functions")
  isok = .TRUE.
  DO iface = 1, 6
    n1 = 32 + 4 * (iface - 1)
    isok = isok .AND. ANY(ABS(shapes%N(n1 + 1:n1 + 4, 1:nips) &
                              - old(n1 + 1:n1 + 4, 1:nips)) .GT. tol)
  END DO
  CALL OK(isok, "CG: functions of each face change")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)
CALL cgFE%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateFE(fe)
  CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: fe
  CALL fe%Initiate( &
    elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, baseContinuity="H1", &
    baseInterpolation="Hierarchical", order=3_I4B, &
    quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
    quadratureOrder=[6_I4B])
  CALL fe%SetOrder(order=3_I4B)
END SUBROUTINE InitiateFE

! Sets the orientation of fe. Then nptrs is the connectivity after
! FixOrientOfNptrs. The shape functions before and after are in old and
! shapes; isSame tells if they are equal.
SUBROUTINE Orient(fe, isSame)
  CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: fe
  LOGICAL, INTENT(OUT) :: isSame
  INTEGER(I4B) :: nips

  CALL fe%GetQuadraturePoints(quad)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  nips = shapes%nips
  old = shapes%N(1:64, 1:nips)

  CALL fe%SetOrientation(cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                         faceOrient=faceOrient, edgeOrient=edgeOrient, &
                         tCell=3_I4B, tFace=6_I4B, tEdge=12_I4B)
  nptrs = ids
  CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=64_I4B)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  isSame = ALL(ABS(shapes%N(1:64, 1:nips) - old) .LT. tol)
END SUBROUTINE Orient

END PROGRAM main
