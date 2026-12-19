!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of
!   TetrahedronH1DGHierarchicalFE_
!
! A quartic tetrahedron has 35 functions: 4 for the vertices, 3 for each
! edge, 3 for each face and 1 for the cell. Edges 1, 3 and 6 get the
! orientation -1. Each face gets another orientation, and none is the
! identity or the default of the element.
!
! - Test 1: the pointer constructor allocates the element, and SetOrder
!   gives the quartic DOF count.
! - Test 2: the DG element ignores the orientation. The connectivity and
!   the shape functions stay the same.
! - Test 3: the shape functions of the continuous element
!   TetrahedronH1HierarchicalFE_ follow the same orientation. The second
!   function of the three edges changes its sign, and some functions of
!   each face change. This shows that Test 2 can detect a change. The
!   connectivity stays the same, also in the continuous element.
!
! Changes:
!
! - 2026-12-19: uses an initiated quartic element and compares it with the
!   continuous element.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
USE TetrahedronH1DGHierarchicalFE_Class, ONLY: TetrahedronH1DGHierarchicalFE_
USE TetrahedronH1DGHierarchicalFE_Class, ONLY: &
  TetrahedronH1DGHierarchicalFEPointer
USE TetrahedronH1HierarchicalFE_Class, ONLY: TetrahedronH1HierarchicalFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
! Global numbers of the vertices of each face, in four of the six
! orientations of a triangle. [1, 2, 3] would be the identity, and
! [3, 1, 2] gives the default [1, 1] of an element without orientation.
INTEGER(I4B), PARAMETER :: gnum(3, 4) = RESHAPE( &
                           [2, 3, 1, 1, 3, 2, 3, 2, 1, 2, 1, 3], [3, 4])
INTEGER(I4B), PARAMETER :: edgeOrient(6) = [-1, 1, -1, 1, 1, -1]
TYPE(TetrahedronH1DGHierarchicalFE_), POINTER :: dgFE
TYPE(TetrahedronH1HierarchicalFE_) :: cgFE
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
REAL(DFP), ALLOCATABLE :: old(:, :)
INTEGER(I4B) :: ids(35), nptrs(35), faceOrient(3, 4), face(3), &
                sorted(3), ii
LOGICAL :: isSame

CALL e%SetQuietMode(math%yes)

ids = [(ii, ii=1, 35)]
faceOrient = 1
DO ii = 1, 4
  face = gnum(:, ii)
  CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                  faceOrient=faceOrient(:, ii))
END DO

! Test 1: pointer constructor and quartic DOF count
dgFE => TetrahedronH1DGHierarchicalFEPointer()
CALL OK(ASSOCIATED(dgFE), "TetrahedronH1DGHierarchicalFEPointer allocates")
CALL OK(.NOT. dgFE%isInit, "element is not initiated")
CALL InitiateFE(dgFE)
CALL OK(dgFE%opt%GetTotalDOF() .EQ. 35_I4B, "quartic DOF count")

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
  DO iedge = 1, 6
    n1 = 4 + 3 * (iedge - 1)
    isok = isok .AND. ALL(ABS(shapes%N(n1 + 1:n1 + 3:2, 1:nips) &
                              - old(n1 + 1:n1 + 3:2, 1:nips)) .LT. tol)
    isok = isok .AND. ALL(ABS(shapes%N(n1 + 2, 1:nips) &
                              - edgeOrient(iedge) * old(n1 + 2, 1:nips)) &
                          .LT. tol)
  END DO
  CALL OK(isok, "CG: edges 1, 3 and 6 change the sign of odd functions")
  isok = .TRUE.
  DO iface = 1, 4
    n1 = 22 + 3 * (iface - 1)
    isok = isok .AND. ANY(ABS(shapes%N(n1 + 1:n1 + 3, 1:nips) &
                              - old(n1 + 1:n1 + 3, 1:nips)) .GT. tol)
  END DO
  CALL OK(isok, "CG: functions of each face change")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)
CALL cgFE%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateFE(fe)
  CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: fe
  CALL fe%Initiate( &
    elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, baseContinuity="H1", &
    baseInterpolation="Hierarchical", order=4_I4B, &
    quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
    quadratureOrder=[8_I4B])
  CALL fe%SetOrder(order=4_I4B)
END SUBROUTINE InitiateFE

! Sets the orientation of fe. Then nptrs is the connectivity after
! FixOrientOfNptrs. The shape functions before and after are in old and
! shapes; isSame tells if they are equal.
SUBROUTINE Orient(fe, isSame)
  CLASS(TetrahedronH1HierarchicalFE_), INTENT(INOUT) :: fe
  LOGICAL, INTENT(OUT) :: isSame
  INTEGER(I4B) :: nips

  CALL fe%GetQuadraturePoints(quad)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  nips = shapes%nips
  old = shapes%N(1:35, 1:nips)

  CALL fe%SetOrientation(cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                         faceOrient=faceOrient, edgeOrient=edgeOrient, &
                         tCell=3_I4B, tFace=4_I4B, tEdge=6_I4B)
  nptrs = ids
  CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=35_I4B)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  isSame = ALL(ABS(shapes%N(1:35, 1:nips) - old) .LT. tol)
END SUBROUTINE Orient

END PROGRAM main
