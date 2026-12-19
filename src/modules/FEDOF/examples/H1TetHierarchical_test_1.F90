!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: H1 hierarchical continuity on a tetrahedron mesh
!
! The fixture h1_tet4_cube.msh.txt is a unit cube cut into six
! Tetrahedron4 elements. Some elements see a shared edge in the opposite
! direction, and some list a shared face in another order. Each element
! has its own order; an edge or a face has the lowest order of its
! elements. For several sets of orders the test checks these things.
!
! - Test 1: the number of DOFs of the mesh and of each element, and
!   FixOrientOfNptrs leaves the connectivity unchanged.
! - Test 2: for every two elements with a common edge or face, every
!   global basis function has the same value and the same tangential
!   derivatives there in both elements.
! - Test 3: the L2 projection of f = ((1 + x + 2y - z) / 4)**m, with m the
!   lowest order, gives back f and its gradient in every element. The
!   factor 1 / 4 keeps f below 1.
!
! Run from this examples directory. The test writes the mesh to
! H1TetHierarchical_test_1.h5 and deletes it at the end.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "H1TetHierarchical_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
INTEGER(I4B), PARAMETER :: orders(6, 9) = RESHAPE( &
                           [1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, &
                            3, 3, 3, 3, 3, 3, 4, 4, 4, 4, 4, 4, &
                            5, 5, 5, 5, 5, 5, 1, 2, 3, 4, 5, 6, &
                            5, 4, 5, 4, 5, 4, 6, 3, 4, 5, 3, 4, &
                            4, 5, 6, 6, 5, 4], [6, 9])
! Points of a common face or edge, in barycentric coordinates
INTEGER(I4B), PARAMETER :: np = 4
REAL(DFP), PARAMETER :: bary3(3, np) = RESHAPE( &
                        [0.2_DFP, 0.3_DFP, 0.5_DFP, &
                         0.61_DFP, 0.27_DFP, 0.12_DFP, &
                         0.08_DFP, 0.75_DFP, 0.17_DFP, &
                         0.37_DFP, 0.0_DFP, 0.63_DFP], [3, np])
REAL(DFP), PARAMETER :: bary2(2, np) = RESHAPE( &
                        [0.15_DFP, 0.85_DFP, 0.42_DFP, 0.58_DFP, &
                         0.71_DFP, 0.29_DFP, 0.0_DFP, 1.0_DFP], [2, np])
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: obj, geometry
TYPE(ElemShapeData_) :: shapes, geoShapes
TYPE(QuadraturePoint_) :: quad
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractFE_), POINTER :: fe, geo
REAL(DFP), ALLOCATABLE :: basis(:, :, :), tang(:, :, :, :), mass(:, :), &
                          rhs(:)
REAL(DFP) :: xij(3, 4), corner(3, 4), coord(3), points(4, np), s, uh, &
             grad(3), dir(3), physical(3, np, 2)
INTEGER(I4B) :: icase, p(6), m, iel, jel, kel, ii, jj, kk, q, tdof, ncon, &
                ncoord, nv, con(84), nptrs(84), nodes(4), cells(4, 6), &
                shared(4), ns, nFaces, &
                nEdges, v1, v2, v3, want, wantCell(6), low, unitno
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok, isValue, isTang, isPoint

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename="./fixtures/h1_tet4_cube.msh.txt", &
                  status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()
CALL meshfile%Initiate(filename=h5name, mode="NEW")
CALL meshfile%SetOverwriteStat(.TRUE.)
CALL meshfile%OPEN()
CALL msh%Export(hdf5=meshfile, group="")
CALL msh%DEALLOCATE()
CALL dom%Initiate(meshfile, "")
mesh => dom%GetMeshPointer()

DO iel = 1, 6
  CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                             opt="V", ans=nodes, tsize=nv)
  cells(:, iel) = nodes
END DO

CALL geometry%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Hierarchical")

DO icase = 1, SIZE(orders, 2)
  p = orders(:, icase)
  m = MINVAL(p)
  msg = "orders"
  DO iel = 1, 6
    msg = msg//" "//ToString(p(iel))
  END DO
  msg = msg//": "
  CALL obj%Initiate(order=p, islocal=math%yes, dom=dom, &
                    baseContinuity="H1", baseInterpolation="Hierarchical")

  ! Test 1: number of DOFs. An edge or face is a set of nodes; its order
  ! is the lowest one of the elements that hold all of them.
  want = 8
  wantCell = 4 + (p - 1) * (p - 2) * (p - 3) / 6
  want = want + SUM(wantCell - 4)
  nEdges = 0
  nFaces = 0
  DO v1 = 1, 8
    DO v2 = v1 + 1, 8
      low = Lowest([v1, v2])
      IF (low .GT. 0) THEN
        nEdges = nEdges + 1
        want = want + low - 1
        CALL AddToCells([v1, v2], low - 1)
      END IF
      DO v3 = v2 + 1, 8
        low = Lowest([v1, v2, v3])
        IF (low .GT. 0) THEN
          nFaces = nFaces + 1
          want = want + (low - 1) * (low - 2) / 2
          CALL AddToCells([v1, v2, v3], (low - 1) * (low - 2) / 2)
        END IF
      END DO
    END DO
  END DO
  tdof = obj%GetTotalDOF()
  IF (icase .EQ. 1) CALL OK(nEdges .EQ. 19 .AND. nFaces .EQ. 18, &
                            "19 edges and 18 faces")
  CALL OK(tdof .EQ. want, msg//"DOFs of the mesh")

  isok = .TRUE.
  DO iel = 1, 6
    CALL GetCell(iel)
    isok = isok .AND. ncon .EQ. wantCell(iel)
    isok = isok .AND. fe%opt%GetTotalDOF() .EQ. wantCell(iel)
    nptrs(1:ncon) = con(1:ncon)
    CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=ncon)
    isok = isok .AND. ALL(nptrs(1:ncon) .EQ. con(1:ncon))
  END DO
  CALL OK(isok, msg//"DOFs of each element")

  ! Test 2: traces on common faces and edges
  IF (ALLOCATED(basis)) DEALLOCATE (basis, tang, mass, rhs)
  ALLOCATE (basis(tdof, np, 2), tang(tdof, 2, np, 2), mass(tdof, tdof), &
            rhs(tdof))
  isPoint = .TRUE.
  isValue = .TRUE.
  isTang = .TRUE.
  nFaces = 0
  nEdges = 0
  DO iel = 1, 6
    pairLoop: DO jel = iel + 1, 6
      ns = 0
      DO ii = 1, 4
        IF (ANY(cells(:, jel) .EQ. cells(ii, iel))) THEN
          ns = ns + 1
          shared(ns) = cells(ii, iel)
        END IF
      END DO
      IF (ns .LT. 2) CYCLE pairLoop
      IF (ns .EQ. 2) nEdges = nEdges + 1
      IF (ns .EQ. 3) nFaces = nFaces + 1
      basis = 0.0_DFP
      tang = 0.0_DFP
      DO kel = 1, 2
        CALL Traces(MERGE(iel, jel, kel .EQ. 1), kel)
      END DO
      isPoint = isPoint .AND. ALL(ABS(physical(:, :, 1) &
                                      - physical(:, :, 2)) .LT. tol)
      isValue = isValue .AND. ALL(ABS(basis(:, :, 1) - basis(:, :, 2)) &
                                  .LT. tol)
      isTang = isTang .AND. ALL(ABS(tang(:, :, :, 1) - tang(:, :, :, 2)) &
                                .LT. tol)
    END DO pairLoop
  END DO
  IF (icase .EQ. 1) CALL OK(nFaces .EQ. 6 .AND. nEdges .GT. 0, &
                            "six common faces, and more common edges")
  CALL OK(isPoint, msg//"same points from both elements")
  CALL OK(isValue, msg//"basis functions are continuous")
  CALL OK(isTang, msg//"tangential derivatives are continuous")

  ! Test 3: L2 projection of f
  mass = 0.0_DFP
  rhs = 0.0_DFP
  DO iel = 1, 6
    CALL GetCell(iel)
    CALL fe%GetQuadraturePoints(quad)
    CALL GetShapes()
    DO q = 1, shapes%nips
      s = 0.25_DFP + DOT_PRODUCT(c, shapes%coord(1:3, q))
      uh = shapes%ws(q) * shapes%js(q)
      DO jj = 1, ncon
        mass(con(1:ncon), con(jj)) = mass(con(1:ncon), con(jj)) &
                                     + uh * shapes%N(1:ncon, q) &
                                     * shapes%N(jj, q)
      END DO
      rhs(con(1:ncon)) = rhs(con(1:ncon)) + uh * s**m * shapes%N(1:ncon, q)
    END DO
  END DO
  CALL Solve(mass, rhs)

  isok = .TRUE.
  DO iel = 1, 6
    CALL GetCell(iel)
    CALL fe%GetQuadraturePoints(quad)
    CALL GetShapes()
    DO q = 1, shapes%nips
      s = 0.25_DFP + DOT_PRODUCT(c, shapes%coord(1:3, q))
      uh = DOT_PRODUCT(rhs(con(1:ncon)), shapes%N(1:ncon, q))
      grad = MATMUL(rhs(con(1:ncon)), shapes%dNdXt(1:ncon, 1:3, q))
      isok = isok .AND. ABS(uh - s**m) .LT. tol
      isok = isok .AND. ALL(ABS(grad - m * s**(m - 1) * c) .LT. tol)
    END DO
  END DO
  CALL OK(isok, msg//"the projection gives back f and its gradient")
END DO

fe => NULL()
geo => NULL()
mesh => NULL()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACTION="READ")
CLOSE (unitno, STATUS="DELETE")

CONTAINS

! Lowest order of the elements that hold all nodes v; 0 if there is none
FUNCTION Lowest(v) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: v(:)
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: i

  ans = 0
  DO i = 1, 6
    IF (Holds(i, v)) ans = MERGE(p(i), MIN(ans, p(i)), ans .EQ. 0)
  END DO
END FUNCTION Lowest

! True if element i holds all nodes v
FUNCTION Holds(i, v) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, v(:)
  LOGICAL :: ans
  INTEGER(I4B) :: k

  ans = .TRUE.
  DO k = 1, SIZE(v)
    ans = ans .AND. ANY(cells(:, i) .EQ. v(k))
  END DO
END FUNCTION Holds

! Adds n DOFs to the count of each element that holds all nodes v
SUBROUTINE AddToCells(v, n)
  INTEGER(I4B), INTENT(IN) :: v(:), n
  INTEGER(I4B) :: i

  DO i = 1, 6
    IF (Holds(i, v)) wantCell(i) = wantCell(i) + n
  END DO
END SUBROUTINE AddToCells

! Values and tangential derivatives of the basis functions of element
! icell on the common nodes, in column k of basis and tang
SUBROUTINE Traces(icell, k)
  INTEGER(I4B), INTENT(IN) :: icell, k
  INTEGER(I4B) :: loc(3)

  CALL GetCell(icell)
  CALL fe%opt%GetRefElemCoord(ans=corner, nrow=ii, ncol=jj)
  DO kk = 1, ns
    loc(kk) = FINDLOC(nodes, shared(kk), DIM=1)
  END DO
  points = 1.0_DFP
  IF (ns .EQ. 3) THEN
    points(1:3, :) = MATMUL(corner(:, loc(1:3)), bary3)
  ELSE
    points(1:3, :) = MATMUL(corner(:, loc(1:2)), bary2)
  END IF
  CALL Initiate(quad, points=points)
  CALL GetShapes()
  physical(:, :, k) = shapes%coord(1:3, 1:np)
  DO q = 1, np
    basis(con(1:ncon), q, k) = shapes%N(1:ncon, q)
    DO kk = 2, ns
      dir = xij(:, loc(kk)) - xij(:, loc(1))
      tang(con(1:ncon), kk - 1, q, k) = &
        MATMUL(shapes%dNdXt(1:ncon, 1:3, q), dir)
    END DO
  END DO
END SUBROUTINE Traces

! Sets fe, geo, nodes, xij and con for element icell
SUBROUTINE GetCell(icell)
  INTEGER(I4B), INTENT(IN) :: icell
  INTEGER(I4B) :: k

  CALL obj%SetFE(globalElement=icell, islocal=math%yes)
  fe => obj%GetFEPointer(globalElement=icell, islocal=math%yes)
  CALL geometry%SetFE(globalElement=icell, islocal=math%yes)
  geo => geometry%GetFEPointer(globalElement=icell, islocal=math%yes)
  nodes = cells(:, icell)
  DO k = 1, 4
    CALL mesh%GetNodeCoord(globalNode=nodes(k), nodeCoord=coord, &
                           tsize=ncoord)
    xij(:, k) = coord
  END DO
  CALL obj%GetConnectivity_(globalElement=icell, islocal=math%yes, &
                            opt="A", ans=con, tsize=ncon)
END SUBROUTINE GetCell

! Shape data of fe at the points quad
SUBROUTINE GetShapes()
  CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                 geoelemsd=geoShapes)
END SUBROUTINE GetShapes

! Solves a * x = b with the Cholesky factor of a; x replaces b
PURE SUBROUTINE Solve(a, b)
  REAL(DFP), INTENT(INOUT) :: a(:, :), b(:)
  INTEGER(I4B) :: n, i, j

  n = SIZE(b)
  DO j = 1, n
    a(j:n, j) = a(j:n, j) - MATMUL(a(j:n, 1:j - 1), a(j, 1:j - 1))
    a(j:n, j) = a(j:n, j) / SQRT(a(j, j))
  END DO
  DO i = 1, n
    b(i) = (b(i) - DOT_PRODUCT(a(i, 1:i - 1), b(1:i - 1))) / a(i, i)
  END DO
  DO i = n, 1, -1
    b(i) = (b(i) - DOT_PRODUCT(a(i + 1:n, i), b(i + 1:n))) / a(i, i)
  END DO
END SUBROUTINE Solve

END PROGRAM main
