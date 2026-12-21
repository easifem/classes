!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: H1 Lagrange continuity across a rotated shared face
!
! The fixture h1_hex8_box.msh.txt is a unit cube cut at x = 1/2 into two
! Hexahedron8 elements. A hexahedron has 24 rotated numberings. The test
! gives both cells another numbering in each of 24 cases, and writes the
! mesh to H1HexLagrange_test_3.msh and .h5, which it deletes. It checks that
! the shared face becomes each of the six faces of both cells, with all
! four rotations between the cells and all eight orientations.
!
! For orders 3 and 4 and each case the test checks:
!
! - Test 1: FixOrientOfNptrs puts the global DOFs of a cell in the order
!   of its interpolation points. Each global DOF gets the same point
!   from both cells.
! - Test 2: the values of f = ((1 + x + 2y - z) / 4)**p at these points
!   give back f and its gradient at the quadrature points of both cells.
!
! H1HexLagrange_test_2.F90 has only a transposed shared face.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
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
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fixture = "./fixtures/h1_hex8_box.msh.txt"
CHARACTER(*), PARAMETER :: mshname = "H1HexLagrange_test_3.msh"
CHARACTER(*), PARAMETER :: h5name = "H1HexLagrange_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
INTEGER(I4B), PARAMETER :: equi = TypeInterpolationOpt%Equidistance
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
REAL(DFP), ALLOCATABLE :: dofCoord(:, :), dofVal(:)
LOGICAL, ALLOCATABLE :: isSet(:)
REAL(DFP) :: xij(3, 8), points(3, 125), s, uh, grad(3)
INTEGER(I4B) :: icase, p, iel, ii, q, k, tdof, ncon, nrow, ncol, nv, &
                con(125), nptrs(125), nodes(8), faceCon(4, 6)
LOGICAL :: isok1, isok2, seenFace(6, 2), seenRotation(4), seenOrient(4, 2)
CHARACTER(:), ALLOCATABLE :: msg

CALL e%SetQuietMode(math%yes)

faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                       baseContinuity="H1")
seenFace = .FALSE.
seenRotation = .FALSE.
seenOrient = .FALSE.

DO icase = 1, 24
  CALL ReadMesh(r1=icase, r2=MOD(5 * icase, 24) + 1)
  CALL RecordFace()
  CALL geometry%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Lagrange", ipType=equi)

  DO p = 3, 4
    msg = "case "//ToString(icase)//", order "//ToString(p)//": "
    CALL obj%Initiate(order=p, dom=dom, baseContinuity="H1", &
                      baseInterpolation="Lagrange", ipType=equi)
    tdof = obj%GetTotalDOF()
    IF (ALLOCATED(dofCoord)) DEALLOCATE (dofCoord, dofVal, isSet)
    ALLOCATE (dofCoord(3, tdof), dofVal(tdof), isSet(tdof))
    isSet = .FALSE.
    dofCoord = 0.0_DFP

    ! Test 1: one point per global DOF
    isok1 = .TRUE.
    DO iel = 1, 2
      CALL GetCell(iel)
      CALL fe%GetInterpolationPoints( &
        xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[p], &
        ipType=[equi])
      nptrs(1:ncon) = con(1:ncon)
      CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=ncon)
      DO k = 1, ncon
        ii = nptrs(k)
        IF (isSet(ii)) THEN
          isok1 = isok1 .AND. &
                  ALL(ABS(dofCoord(:, ii) - points(:, k)) .LT. tol)
        ELSE
          dofCoord(:, ii) = points(:, k)
          isSet(ii) = .TRUE.
        END IF
      END DO
    END DO
    CALL OK(isok1 .AND. ALL(isSet), msg//"one point per global DOF")

    ! Test 2: interpolation of f with the global shape functions
    isok2 = .TRUE.
    dofVal = (0.25_DFP + MATMUL(c, dofCoord))**p
    DO iel = 1, 2
      CALL GetCell(iel)
      CALL fe%GetQuadraturePoints(quad)
      CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
      CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
      CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                     geoelemsd=geoShapes)
      DO q = 1, shapes%nips
        s = 0.25_DFP + DOT_PRODUCT(c, shapes%coord(1:3, q))
        uh = DOT_PRODUCT(dofVal(con(1:ncon)), shapes%N(1:ncon, q))
        grad = MATMUL(dofVal(con(1:ncon)), shapes%dNdXt(1:ncon, 1:3, q))
        isok2 = isok2 .AND. ABS(uh - s**p) .LT. tol
        isok2 = isok2 .AND. ALL(ABS(grad - p * s**(p - 1) * c) .LT. tol)
      END DO
    END DO
    CALL OK(isok2, msg//"interpolates f and its gradient")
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
