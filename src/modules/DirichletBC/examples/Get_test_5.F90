!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Dirichlet BC on a mesh of hierarchical hexahedra
!
! The fixture h1_hex8_box.msh.txt is a unit cube cut at x = 1/2 into two
! Hexahedron8 elements. The condition acts on surfaces 1 to 6, the
! complete boundary of the cube. The boundary has 12 vertices, 20 edges
! and 10 quadrangles. Four of the edges belong to both cells.
!
! Each cell has its own order, and the shared edges have the lower one,
! m. For several pairs of orders of a continuous hierarchical space the
! test checks:
!
! - GetTotalNodeNum gives the vertex entries plus the DOFs inside the
!   boundary edges and faces,
! - GetNodeNumber and Get give the same DOFs,
! - these DOFs are exactly the DOFs whose function is not zero on the
!   boundary, and each edge and face DOF comes once. A vertex DOF can
!   come more than once, because MeshSelection_%GetNodeNum gives the
!   nodes of each surface,
! - for f = ((1 + x + 2y - z) / 4)**m the boundary functions times the
!   values give f at points of each boundary face,
! - a constant condition gives the constant at these points.
!
! Run from this examples directory. The test writes the mesh to
! Get_test_5.h5 and deletes it at the end.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE MSHFile_Class, ONLY: MSHFile_
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "Get_test_5.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: c(3) = [0.25_DFP, 0.5_DFP, -0.25_DFP]
INTEGER(I4B), PARAMETER :: pairs(2, 7) = RESHAPE( &
                           [1, 1, 2, 2, 3, 3, 4, 4, 1, 3, 4, 2, 3, 4], &
                           [2, 7])
! Points of a reference face, on its edges and inside. Each reference
! face has np points.
INTEGER(I4B), PARAMETER :: np = 25
REAL(DFP), PARAMETER :: s(5) = [-1.0_DFP, -0.47_DFP, 0.12_DFP, 0.64_DFP, &
                                1.0_DFP]
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_), TARGET :: dom
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP), ALLOCATABLE :: basis(:, :), x(:, :)
INTEGER(I4B) :: icase, p(2), m, npoint, unitno
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

funcptr => BoundaryValue

CALL msh%Initiate(filename="./fixtures/h1_hex8_box.msh.txt", &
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

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=2, meshID=[1, 2, 3, 4, 5, 6])
CALL boundary%Set()

CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Hierarchical")

DO icase = 1, SIZE(pairs, 2)
  p = pairs(:, icase)
  m = MINVAL(p)
  label = "orders "//ToString(p(1))//", "//ToString(p(2))//": "
  CALL fedof%Initiate( &
    order=p, islocal=math%yes, dom=dom, baseContinuity="H1", &
    baseInterpolation="Hierarchical", quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], quadratureIsOrder=math%yes, &
    quadratureOrder=[8_I4B])
  CALL SetBoundaryBasis()
  CALL OK(npoint .EQ. 10 * np, label//"ten boundary faces")

  ! Test 1: user function
  CALL TestBC(isUserFunction=math%yes, label=label//"function: ")

  ! Test 2: constant value
  CALL TestBC(isUserFunction=math%no, label=label//"constant: ")
END DO

mesh => NULL()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACTION="READ")
CLOSE (unitno, STATUS="DELETE")

CONTAINS

!----------------------------------------------------------------------------
!                                                           SetBoundaryBasis
!----------------------------------------------------------------------------

! All global functions at points of the boundary faces, from the shape
! functions of the cells
SUBROUTINE SetBoundaryBasis()
  CLASS(AbstractFE_), POINTER :: fe, geo
  TYPE(ElemShapeData_) :: shapes, geoShapes
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: xij(3, 8), points(4, np)
  INTEGER(I4B) :: iel, axis, iside, i1, i2, ip, nrow, ncol, ncon, con(125)

  IF (ALLOCATED(basis)) DEALLOCATE (basis, x)
  ALLOCATE (basis(fedof%GetTotalDOF(), 12 * np), x(3, 12 * np))
  basis = 0.0_DFP
  npoint = 0

  DO iel = 1, mesh%GetTotalElements()
    CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
    fe => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
    geo => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                opt="A", ans=con, tsize=ncon)

    DO axis = 1, 3
      sideLoop: DO iside = -1, 1, 2
        points = 1.0_DFP
        ip = 0
        DO i2 = 1, 5
          DO i1 = 1, 5
            ip = ip + 1
            points(axis, ip) = REAL(iside, DFP)
            points(MOD(axis, 3) + 1, ip) = s(i1)
            points(MOD(axis + 1, 3) + 1, ip) = s(i2)
          END DO
        END DO
        CALL Initiate(quad, points=points)
        CALL geo%GetLocalElemShapeData(elemsd=geoShapes, quad=quad)
        CALL fe%GetLocalElemShapeData(elemsd=shapes, quad=quad)
        CALL fe%GetGlobalElemShapeData(elemsd=shapes, xij=xij, &
                                       geoelemsd=geoShapes)

        ! Skip the face shared by the two cells
        IF (.NOT. OnBoundary(shapes%coord(1:3, 13))) CYCLE sideLoop
        basis(con(1:ncon), npoint + 1:npoint + np) = shapes%N(1:ncon, 1:np)
        x(:, npoint + 1:npoint + np) = shapes%coord(1:3, 1:np)
        npoint = npoint + np
      END DO sideLoop
    END DO
  END DO
  fe => NULL()
  geo => NULL()
END SUBROUTINE SetBoundaryBasis

!----------------------------------------------------------------------------
!                                                                     TestBC
!----------------------------------------------------------------------------

SUBROUTINE TestBC(isUserFunction, label)
  LOGICAL(LGT), INTENT(IN) :: isUserFunction
  CHARACTER(*), INTENT(IN) :: label

  TYPE(DirichletBC_) :: dbc
  TYPE(UserFunction_), POINTER :: func
  !! dbc frees it
  INTEGER(I4B), ALLOCATABLE :: nodeNum(:), nodeNum2(:), count(:)
  REAL(DFP), ALLOCATABLE :: nodalValue(:, :), u(:)
  REAL(DFP) :: want
  INTEGER(I4B) :: total, nrow, ncol, tsize, i1, i2, i3, ii, tdof, nvert
  LOGICAL(LGT) :: isok

  IF (isUserFunction) THEN
    CALL dbc%Initiate(boundary=boundary, dom=dom, isUserFunction=math%yes, &
                      nodalValueType=fevaropt%space)
    ALLOCATE (func)
    CALL func%Initiate(name="g", returnType=fevaropt%scalar, &
                       argType=fevaropt%space, numArgs=4_I4B, &
                       numReturns=1_I4B)
    CALL func%SetScalarFunctionPointer(funcptr)
    CALL dbc%Set(userFunction=func)
  ELSE
    CALL dbc%Initiate(boundary=boundary, dom=dom, &
                      nodalValueType=fevaropt%constant)
    CALL dbc%Set(constantNodalValue=2.5_DFP)
  END IF

  ! Each cell has eight boundary edges and five boundary faces of its own
  total = dbc%GetTotalNodeNum(fedof)
  nvert = boundary%GetTotalNodeNum(dom=dom)
  CALL OK(total .EQ. nvert + 4 * (m - 1) &
          + SUM(8 * (p - 1) + 5 * (p - 1)**2), label//"GetTotalNodeNum")

  tdof = fedof%GetTotalDOF()
  ! extra space, so that the test does not write out of bounds
  ALLOCATE (nodeNum(total + 100), nodeNum2(total + 100))
  ALLOCATE (nodalValue(total + 100, 1), count(tdof), u(tdof))

  CALL dbc%GetNodeNumber(fedof=fedof, nodeNum=nodeNum, tsize=tsize, &
                         iNodeOnNode=i1, iNodeOnFace=i2, iNodeOnEdge=i3)
  CALL OK(tsize .EQ. total, label//"GetNodeNumber: size")

  CALL dbc%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum2, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. total .AND. ncol .EQ. 1, label//"Get: size")

  isok = nrow .EQ. tsize
  IF (isok) isok = ALL(nodeNum(1:nrow) .EQ. nodeNum2(1:nrow))
  CALL OK(isok, label//"GetNodeNumber and Get give the same DOFs")

  isok = ALL(nodeNum2(1:nrow) .GE. 1) .AND. ALL(nodeNum2(1:nrow) .LE. tdof)
  CALL OK(isok, label//"DOFs are valid")
  IF (.NOT. isok) RETURN

  ! Every boundary DOF and no other DOF. The first DOFs belong to the
  ! vertices, one for each mesh node.
  count = 0
  DO ii = 1, nrow
    count(nodeNum2(ii)) = count(nodeNum2(ii)) + 1
  END DO
  isok = .TRUE.
  DO ii = 1, tdof
    IF (ALL(ABS(basis(ii, 1:npoint)) .LT. tol)) THEN
      isok = isok .AND. count(ii) .EQ. 0
    ELSE IF (ii .LE. mesh%GetTotalNodes()) THEN
      isok = isok .AND. count(ii) .GE. 1
    ELSE
      isok = isok .AND. count(ii) .EQ. 1
    END IF
  END DO
  CALL OK(isok, label//"each boundary DOF, each edge and face DOF once")

  u = 0.0_DFP
  DO ii = 1, nrow
    u(nodeNum2(ii)) = nodalValue(ii, 1)
  END DO
  isok = .TRUE.
  DO ii = 1, npoint
    want = 2.5_DFP
    IF (isUserFunction) want = (0.25_DFP + DOT_PRODUCT(c, x(:, ii)))**m
    isok = isok .AND. ABS(DOT_PRODUCT(u, basis(:, ii)) - want) .LT. tol
  END DO
  CALL OK(isok, label//"value at points of the boundary faces")

  CALL dbc%DEALLOCATE()
END SUBROUTINE TestBC

!----------------------------------------------------------------------------
!                                                                 OnBoundary
!----------------------------------------------------------------------------

FUNCTION OnBoundary(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(3)
  LOGICAL(LGT) :: ans
  ans = ANY(ABS(x) .LT. tol) .OR. ANY(ABS(x - 1.0_DFP) .LT. tol)
END FUNCTION OnBoundary

!----------------------------------------------------------------------------
!                                                              BoundaryValue
!----------------------------------------------------------------------------

! Polynomial of degree m, so that the projection is exact
SUBROUTINE BoundaryValue(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = (0.25_DFP + DOT_PRODUCT(c, args(1:3)))**m
END SUBROUTINE BoundaryValue

END PROGRAM main
