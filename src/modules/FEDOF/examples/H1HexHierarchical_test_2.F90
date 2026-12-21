!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: H1 hierarchical continuity across a rotated shared face
!
! The fixture h1_hex8_box.msh.txt is a unit cube cut at x = 1/2 into two
! Hexahedron8 elements. A hexahedron has 24 rotated numberings. The test
! gives both cells another numbering in each of 24 cases, and writes the
! mesh to H1HexHierarchical_test_2.msh and .h5, which it deletes. It
! checks that the shared face becomes each of the six faces of both
! cells, with all four rotations between the cells and all eight
! orientations.
!
! The cells have the orders 3, 3 and 4, 3 and 3, 4. For each case the test
! takes points on the edges and inside the shared face. It checks:
!
! - Test 1: the points have the same physical coordinates in both cells.
! - Test 2: every global basis function has the same value at these
!   points in both cells.
! - Test 3: the DOFs of the shared face and of its edges are not zero
!   there, so Test 2 compares all 16 functions of a cubic face.
!
! H1HexHierarchical_test_1.F90 has only a transposed shared face.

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
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE MSHFile_Class, ONLY: MSHFile_
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fixture = "./fixtures/h1_hex8_box.msh.txt"
CHARACTER(*), PARAMETER :: mshname = "H1HexHierarchical_test_2.msh"
CHARACTER(*), PARAMETER :: h5name = "H1HexHierarchical_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: pairs(2, 3) = RESHAPE([3, 3, 4, 3, 3, 4], [2, 3])
! Points (s, t) of the shared face, on its edges and inside
INTEGER(I4B), PARAMETER :: np = 8
REAL(DFP), PARAMETER :: st(2, np) = RESHAPE( &
                        [0.0_DFP, 0.31_DFP, 1.0_DFP, 0.62_DFP, &
                         0.27_DFP, 0.0_DFP, 0.83_DFP, 1.0_DFP, &
                         0.21_DFP, 0.43_DFP, 0.74_DFP, 0.12_DFP, &
                         0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP], [2, np])
! The shared face, as a cycle of nodes
INTEGER(I4B), PARAMETER :: shared(4) = [9, 10, 12, 11]
REAL(DFP), PARAMETER :: corner(3, 8) = RESHAPE([ &
                        -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                        -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
! The two cells of the fixture. They share the nodes 9, 10, 11 and 12.
INTEGER(I4B), PARAMETER :: cells(8, 2) = RESHAPE( &
                           [1, 9, 10, 4, 5, 11, 12, 8, &
                            9, 2, 3, 10, 11, 6, 7, 12], [8, 2])
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_), TARGET :: dom
TYPE(FEDOF_) :: obj, geometry
TYPE(ElemShapeData_) :: shapes, geoShapes
TYPE(QuadraturePoint_) :: quad
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractFE_), POINTER :: fe, geo
REAL(DFP), ALLOCATABLE :: basis(:, :, :)
REAL(DFP) :: xij(3, 8), points(4, np), physical(3, np, 2), w(4)
INTEGER(I4B) :: icase, ipair, iel, ii, q, tdof, ncon, nrow, ncol, nv, &
                con(125), nodes(8), faceCon(4, 6), loc(4)
LOGICAL :: seenFace(6, 2), seenRotation(4), seenOrient(4, 2)
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

faceCon = FacetConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                       baseContinuity="H1")
seenFace = .FALSE.
seenRotation = .FALSE.
seenOrient = .FALSE.

DO icase = 1, 24
  CALL ReadMesh(r1=icase, r2=MOD(5 * icase, 24) + 1)
  CALL RecordFace()
  CALL geometry%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Hierarchical")

  DO ipair = 1, SIZE(pairs, 2)
    msg = "case "//ToString(icase)//", orders "// &
          ToString(pairs(1, ipair))//", "//ToString(pairs(2, ipair))//": "
    CALL obj%Initiate(order=pairs(:, ipair), islocal=math%yes, dom=dom, &
                      baseContinuity="H1", baseInterpolation="Hierarchical")
    tdof = obj%GetTotalDOF()
    IF (ALLOCATED(basis)) DEALLOCATE (basis)
    ALLOCATE (basis(tdof, np, 2))
    basis = 0.0_DFP

    DO iel = 1, 2
      CALL GetCell(iel)
      DO ii = 1, 4
        loc(ii) = FINDLOC(nodes, shared(ii), DIM=1)
      END DO
      points = 1.0_DFP
      DO q = 1, np
        w = [(1.0_DFP - st(1, q)) * (1.0_DFP - st(2, q)), &
             st(1, q) * (1.0_DFP - st(2, q)), st(1, q) * st(2, q), &
             (1.0_DFP - st(1, q)) * st(2, q)]
        points(1:3, q) = MATMUL(corner(:, loc), w)
      END DO
      CALL Initiate(quad, points=points)
      CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
      CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
      CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                     geoelemsd=geoShapes)
      physical(:, :, iel) = shapes%coord(1:3, 1:np)
      basis(con(1:ncon), :, iel) = shapes%N(1:ncon, 1:np)
    END DO

    CALL OK(ALL(ABS(physical(:, :, 1) - physical(:, :, 2)) .LT. tol), &
            msg//"same points from both cells")
    CALL OK(ALL(ABS(basis(:, :, 1) - basis(:, :, 2)) .LT. tol), &
            msg//"basis functions are continuous")
    CALL OK(COUNT(MAXVAL(ABS(basis(:, :, 1)), DIM=2) .GT. tol) .EQ. 16, &
            msg//"16 functions on the shared face")
  END DO

  fe => NULL()
  geo => NULL()
  CALL obj%DEALLOCATE()
  CALL geometry%DEALLOCATE()
  mesh => NULL()
  CALL dom%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
  CALL DeleteFile(mshname)
  CALL DeleteFile(h5name)
END DO

CALL OK(ALL(seenFace), "the shared face is each face of both cells")
CALL OK(ALL(seenRotation), "all four rotations between the cells")
CALL OK(ALL(seenOrient), "all eight orientations of the shared face")

CONTAINS

! Writes the fixture with numbering r1 of cell 1 and r2 of cell 2, and
! reads the mesh
SUBROUTINE ReadMesh(r1, r2)
  INTEGER(I4B), INTENT(IN) :: r1, r2
  TYPE(MSHFile_) :: msh
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iin, iout, ios, elem(3), con0(8), cell

  OPEN (NEWUNIT=iin, FILE=fixture, STATUS="OLD", ACTION="READ")
  OPEN (NEWUNIT=iout, FILE=mshname, STATUS="REPLACE", ACTION="WRITE")
  readLoop: DO
    READ (iin, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    ! Only the two lines of the cells start with 35 and 36
    cell = 0
    IF (line(1:3) .EQ. "35 ") cell = 1
    IF (line(1:3) .EQ. "36 ") cell = 2
    IF (cell .EQ. 0) THEN
      WRITE (iout, "(A)") TRIM(line)
    ELSE
      con0 = cells(Rotation(MERGE(r1, r2, cell .EQ. 1)), cell)
      WRITE (iout, "(*(I0, :, 1X))") 34 + cell, con0
    END IF
  END DO readLoop
  CLOSE (iin)
  CLOSE (iout)

  CALL msh%Initiate(filename=mshname, status="OLD", action="READ")
  CALL msh%OPEN()
  CALL msh%READ()
  CALL meshfile%Initiate(filename=h5name, mode="NEW")
  CALL meshfile%SetOverwriteStat(.TRUE.)
  CALL meshfile%OPEN()
  CALL msh%Export(hdf5=meshfile, group="")
  CALL msh%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
  mesh => dom%GetMeshPointer()
END SUBROUTINE ReadMesh

! Vertices of a hexahedron in rotated numbering r, from 1 to 24. Vertex 1
! goes to one of the eight vertices, and the first direction to one of
! its three edges. The numbering stays positively oriented.
FUNCTION Rotation(r) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: r
  INTEGER(I4B) :: ans(8), ax(3), jj, kk, ll
  REAL(DFP) :: s(3), x(3)

  s = corner(:, (r - 1) / 3 + 1)
  jj = MOD(r - 1, 3)
  ax = [jj, MOD(jj + 1, 3), MOD(jj + 2, 3)] + 1
  IF (PRODUCT(s) .GT. 0.0_DFP) ax([2, 3]) = ax([3, 2])
  DO kk = 1, 8
    x = s
    DO ll = 1, 3
      IF (corner(ll, kk) .GT. 0.0_DFP) x(ax(ll)) = -s(ax(ll))
    END DO
    DO ll = 1, 8
      IF (ALL(ABS(corner(:, ll) - x) .LT. 0.5_DFP)) ans(kk) = ll
    END DO
  END DO
END FUNCTION Rotation

! Records the face number and the orientation of the shared face in each
! cell, and the rotation between the two cells
SUBROUTINE RecordFace()
  INTEGER(I4B) :: iel, iface, face(4, 2), pos, next, prev
  DO iel = 1, 2
    CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                               opt="V", ans=nodes, tsize=nv)
    DO iface = 1, 6
      IF (ALL(nodes(faceCon(:, iface)) .GE. 9)) THEN
        seenFace(iface, iel) = .TRUE.
        face(:, iel) = nodes(faceCon(:, iface))
      END IF
    END DO
    pos = MINLOC(face(:, iel), DIM=1)
    next = face(MOD(pos, 4) + 1, iel)
    prev = face(MOD(pos + 2, 4) + 1, iel)
    seenOrient(pos, MERGE(1, 2, next .LT. prev)) = .TRUE.
  END DO
  seenRotation(FINDLOC(face(:, 2), face(1, 1), DIM=1)) = .TRUE.
END SUBROUTINE RecordFace

SUBROUTINE DeleteFile(name)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: unitno
  OPEN (NEWUNIT=unitno, FILE=name, STATUS="OLD", ACTION="READ")
  CLOSE (unitno, STATUS="DELETE")
END SUBROUTINE DeleteFile

! Sets fe, geo, nodes, xij and con for element iel
SUBROUTINE GetCell(iel)
  INTEGER(I4B), INTENT(IN) :: iel

  CALL obj%SetFE(globalElement=iel, islocal=math%yes)
  fe => obj%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL geometry%SetFE(globalElement=iel, islocal=math%yes)
  geo => geometry%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                             opt="V", ans=nodes, tsize=nv)
  CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                         globalElement=iel, islocal=math%yes)
  CALL obj%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                            opt="A", ans=con, tsize=ncon)
END SUBROUTINE GetCell

END PROGRAM main
