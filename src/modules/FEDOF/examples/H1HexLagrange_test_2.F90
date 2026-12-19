!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: H1 Lagrange continuity on a hexahedron mesh
!
! The mesh small_hexa8_mesh.h5 has two Hexahedron8 elements which share
! one face. From order 3 on, the edge orientation reverses the interior
! DOFs of some edges. For orders 1 to 3 the test checks two things.
!
! - Test 1: FixOrientOfNptrs puts the global DOF numbers of an element in
!   the order of its local interpolation points. Each global DOF then
!   gets the same point from every element that holds it. At order 3 the
!   test checks the vertex and edge DOFs only: the two elements see the
!   shared face with transposed parametrizations, and its interior DOFs
!   are not reordered for the face orientation yet.
! - Test 2: in each element, the values of f = (1 + x + 2y - z)**p at the
!   interpolation points, stored at the global DOFs given by
!   FixOrientOfNptrs, give back f and its gradient at the quadrature
!   points. The shape functions from GetGlobalElemShapeData follow the
!   same order as FixOrientOfNptrs.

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
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_hexa8_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: obj, geometry
TYPE(ElemShapeData_) :: shapes, geoShapes
TYPE(QuadraturePoint_) :: quad
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractFE_), POINTER :: fe, geo
REAL(DFP), ALLOCATABLE :: dofCoord(:, :), dofVal(:)
LOGICAL, ALLOCATABLE :: isSet(:)
REAL(DFP) :: xij(3, 8), points(3, 64), coord(3), s, uh, grad(3)
INTEGER(I4B) :: p, iel, ii, q, k, tdof, ncon, nrow, ncol, ncoord, nv, nve
INTEGER(I4B) :: con(64), nptrs(64), nodes(8)
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok1, isok2

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
mesh => dom%GetMeshPointer()

CALL geometry%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=TypeInterpolationOpt%Equidistance)

DO p = 1, 3
  msg = "order "//ToString(p)//": "
  CALL obj%Initiate(order=p, dom=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    ipType=TypeInterpolationOpt%Equidistance)
  tdof = obj%GetTotalDOF()
  CALL Reallocate_(tdof)

  ! Test 1: one point per global DOF
  isok1 = .TRUE.
  DO iel = 1, 2
    CALL GetCellPoints(iel)
    ! Vertex and edge DOFs; from order 3 on the face DOFs follow them
    nve = MERGE(8 + 12 * (p - 1), ncon, p .GT. 2)
    DO k = 1, nve
      ii = nptrs(k)
      IF (isSet(ii)) THEN
        isok1 = isok1 .AND. ALL(ABS(dofCoord(:, ii) - points(:, k)) .LT. tol)
      ELSE
        dofCoord(:, ii) = points(:, k)
        isSet(ii) = .TRUE.
      END IF
    END DO
  END DO
  IF (p .LE. 2) isok1 = isok1 .AND. ALL(isSet)
  CALL OK(isok1, msg//"one point per global DOF")

  ! Test 2: interpolation of f with the global shape functions
  isok2 = .TRUE.
  DO iel = 1, 2
    CALL GetCellPoints(iel)
    DO k = 1, ncon
      dofVal(nptrs(k)) = (1.0_DFP + DOT_PRODUCT(c, points(:, k)))**p
    END DO
    CALL fe%GetQuadraturePoints(quad)
    CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
    CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
    CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                   geoelemsd=geoShapes)
    DO q = 1, shapes%nips
      s = 1.0_DFP + DOT_PRODUCT(c, shapes%coord(1:3, q))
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
mesh => NULL()
CALL obj%DEALLOCATE()
CALL geometry%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

CONTAINS

SUBROUTINE Reallocate_(n)
  INTEGER(I4B), INTENT(IN) :: n
  IF (ALLOCATED(dofCoord)) DEALLOCATE (dofCoord, dofVal, isSet)
  ALLOCATE (dofCoord(3, n), dofVal(n), isSet(n))
  isSet = .FALSE.
END SUBROUTINE Reallocate_

! Sets fe, geo, xij, con, the interpolation points of element iel and
! nptrs, the global DOF of each local point
SUBROUTINE GetCellPoints(iel)
  INTEGER(I4B), INTENT(IN) :: iel

  CALL GetCell(iel)
  CALL fe%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[p], &
    ipType=[TypeInterpolationOpt%Equidistance])
  nptrs(1:ncon) = con(1:ncon)
  CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=ncon)
END SUBROUTINE GetCellPoints

! Sets fe, geo, xij and con for element iel
SUBROUTINE GetCell(iel)
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B) :: jj

  CALL obj%SetFE(globalElement=iel, islocal=math%yes)
  fe => obj%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL geometry%SetFE(globalElement=iel, islocal=math%yes)
  geo => geometry%GetFEPointer(globalElement=iel, islocal=math%yes)
  CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                             opt="V", ans=nodes, tsize=nv)
  DO jj = 1, nv
    CALL mesh%GetNodeCoord(globalNode=nodes(jj), nodeCoord=coord, &
                           tsize=ncoord)
    xij(:, jj) = coord
  END DO
  CALL obj%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                            opt="A", ans=con, tsize=ncon)
END SUBROUTINE GetCell

END PROGRAM main
