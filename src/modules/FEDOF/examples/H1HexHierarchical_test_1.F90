!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: H1 hierarchical continuity on a hexahedron mesh
!
! The mesh small_hexa8_mesh.h5 has two Hexahedron8 elements which share
! one face: 12 nodes, 20 edges and 11 faces. The two elements see the
! shared face with transposed parametrizations. Each element has its own
! order; the shared face and its four edges have the lower one. For
! several pairs of orders the test checks these things.
!
! - Test 1: the number of DOFs of the mesh and of each element, and
!   FixOrientOfNptrs leaves the connectivity unchanged.
! - Test 2: at points of the shared face, every global basis function has
!   the same value and the same tangential derivatives in both elements.
! - Test 3: the L2 projection of f = ((1 + x + 2y - z) / 4)**m, with m the
!   lower order, gives back f and its gradient in both elements. The
!   factor 1 / 4 keeps f below 1.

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
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_hexa8_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
INTEGER(I4B), PARAMETER :: pairs(2, 8) = RESHAPE( &
                           [1, 1, 2, 2, 3, 3, 4, 4, 1, 3, 3, 2, 2, 4, 4, 3], &
                           [2, 8])
! Points (s, t) of the shared face, on its edges and inside
INTEGER(I4B), PARAMETER :: np = 6
REAL(DFP), PARAMETER :: st(2, np) = RESHAPE( &
                        [0.0_DFP, 0.31_DFP, 1.0_DFP, 0.62_DFP, &
                         0.27_DFP, 0.0_DFP, 0.83_DFP, 1.0_DFP, &
                         0.21_DFP, 0.43_DFP, 0.74_DFP, 0.12_DFP], [2, np])
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: obj, geometry
TYPE(ElemShapeData_) :: shapes, geoShapes
TYPE(QuadraturePoint_) :: quad
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractFE_), POINTER :: fe, geo
REAL(DFP), ALLOCATABLE :: basis(:, :, :), tang(:, :, :, :), mass(:, :), &
                          rhs(:)
REAL(DFP) :: xij(3, 8), coord(3), points(4, np), s, uh, grad(3), &
             physical(3, np, 2), dir(3, 2)
INTEGER(I4B) :: icase, p(2), m, iel, ii, jj, q, tdof, want, ncon, ncoord, &
                nv, con(125), nptrs(125), nodes(8), nodes2(8), shared(4), &
                loc(4), nshared
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
mesh => dom%GetMeshPointer()

! The shared face, as a cycle of global nodes
CALL mesh%GetConnectivity_(globalElement=1_I4B, islocal=math%yes, opt="V", &
                           ans=nodes, tsize=nv)
CALL mesh%GetConnectivity_(globalElement=2_I4B, islocal=math%yes, opt="V", &
                           ans=nodes2, tsize=nv)
nshared = 0
DO ii = 1, 8
  IF (ANY(nodes2 .EQ. nodes(ii))) THEN
    nshared = nshared + 1
    IF (nshared .LE. 4) loc(nshared) = ii
  END IF
END DO
CALL OK(nshared .EQ. 4, "the elements share four nodes")
! The node opposite to the first one differs from it in two directions
DO ii = 2, 4
  IF (COUNT(ABS(corner(:, loc(ii)) - corner(:, loc(1))) .GT. 1.0_DFP) &
      .EQ. 2) loc([3, ii]) = loc([ii, 3])
END DO
shared = nodes(loc)

CALL geometry%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Hierarchical")

DO icase = 1, SIZE(pairs, 2)
  p = pairs(:, icase)
  m = MINVAL(p)
  msg = "orders "//ToString(p(1))//", "//ToString(p(2))//": "
  CALL obj%Initiate(order=p, islocal=math%yes, dom=dom, &
                    baseContinuity="H1", baseInterpolation="Hierarchical")

  ! Test 1: number of DOFs. Eight edges and five faces belong to one
  ! element only.
  tdof = obj%GetTotalDOF()
  want = 12 + 4 * (m - 1) + (m - 1)**2 &
         + SUM(8 * (p - 1) + 5 * (p - 1)**2 + (p - 1)**3)
  CALL OK(tdof .EQ. want, msg//"DOFs of the mesh")

  isok = .TRUE.
  DO iel = 1, 2
    CALL GetCell(iel)
    want = 8 + 4 * (m - 1) + (m - 1)**2 &
           + 8 * (p(iel) - 1) + 5 * (p(iel) - 1)**2 + (p(iel) - 1)**3
    isok = isok .AND. ncon .EQ. want
    isok = isok .AND. fe%opt%GetTotalDOF() .EQ. want
    nptrs(1:ncon) = con(1:ncon)
    CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=ncon)
    isok = isok .AND. ALL(nptrs(1:ncon) .EQ. con(1:ncon))
  END DO
  CALL OK(isok, msg//"DOFs of each element")

  ! Test 2: traces on the shared face
  IF (ALLOCATED(basis)) DEALLOCATE (basis, tang, mass, rhs)
  ALLOCATE (basis(tdof, np, 2), tang(tdof, 2, np, 2), mass(tdof, tdof), &
            rhs(tdof))
  basis = 0.0_DFP
  tang = 0.0_DFP
  DO iel = 1, 2
    CALL GetCell(iel)
    DO ii = 1, 4
      loc(ii) = FINDLOC(nodes, shared(ii), DIM=1)
    END DO
    points = 1.0_DFP
    DO q = 1, np
      points(1:3, q) = Bilinear(corner(:, loc), st(1, q), st(2, q))
    END DO
    CALL Initiate(quad, points=points)
    CALL GetShapes()
    physical(:, :, iel) = shapes%coord(1:3, 1:np)
    DO q = 1, np
      dir(:, 1) = Bilinear(xij(:, loc), 1.0_DFP, st(2, q)) &
                  - Bilinear(xij(:, loc), 0.0_DFP, st(2, q))
      dir(:, 2) = Bilinear(xij(:, loc), st(1, q), 1.0_DFP) &
                  - Bilinear(xij(:, loc), st(1, q), 0.0_DFP)
      basis(con(1:ncon), q, iel) = shapes%N(1:ncon, q)
      tang(con(1:ncon), :, q, iel) = &
        MATMUL(shapes%dNdXt(1:ncon, 1:3, q), dir)
    END DO
  END DO
  CALL OK(ALL(ABS(physical(:, :, 1) - physical(:, :, 2)) .LT. tol), &
          msg//"same points from both elements")
  CALL OK(ALL(ABS(basis(:, :, 1) - basis(:, :, 2)) .LT. tol), &
          msg//"basis functions are continuous")
  CALL OK(ALL(ABS(tang(:, :, :, 1) - tang(:, :, :, 2)) .LT. tol), &
          msg//"tangential derivatives are continuous")

  ! Test 3: L2 projection of f
  mass = 0.0_DFP
  rhs = 0.0_DFP
  DO iel = 1, 2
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
  DO iel = 1, 2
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

CONTAINS

! Sets fe, geo, nodes, xij and con for element iel
SUBROUTINE GetCell(iel)
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B) :: kk

  CALL obj%SetFE(globalElement=iel, islocal=math%yes)
  fe => obj%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL geometry%SetFE(globalElement=iel, islocal=math%yes)
  geo => geometry%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                             opt="V", ans=nodes, tsize=nv)
  DO kk = 1, nv
    CALL mesh%GetNodeCoord(globalNode=nodes(kk), nodeCoord=coord, &
                           tsize=ncoord)
    xij(:, kk) = coord
  END DO
  CALL obj%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                            opt="A", ans=con, tsize=ncon)
END SUBROUTINE GetCell

! Shape data of fe at the points quad
SUBROUTINE GetShapes()
  CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
  CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                 geoelemsd=geoShapes)
END SUBROUTINE GetShapes

! Point (s, t) of the bilinear face with the vertices x
PURE FUNCTION Bilinear(x, s, t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(3, 4), s, t
  REAL(DFP) :: ans(3)
  ans = (1.0_DFP - t) * ((1.0_DFP - s) * x(:, 1) + s * x(:, 2)) &
        + t * ((1.0_DFP - s) * x(:, 4) + s * x(:, 3))
END FUNCTION Bilinear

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
