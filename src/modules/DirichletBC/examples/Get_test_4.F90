!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Boundary DOFs and values of a Dirichlet BC on a hexahedron mesh
!
! The fixture h1_hex8_box.msh.txt is a unit cube cut at x = 1/2 into two
! Hexahedron8 elements. The condition acts on surfaces 1 to 6, the
! complete boundary of the cube. The boundary has 12 vertices, 20 edges
! and 10 quadrangles. The node numbers do not follow the cells, so each
! cell sees two of its edges in the opposite direction (edges 3-4 and
! 7-8 of cell 1, edges 1-2 and 5-6 of cell 2).
!
! For orders 1 to 4 of a continuous Lagrange space the test checks:
!
! - GetTotalNodeNum gives the vertex entries plus 20 (p - 1) edge DOFs
!   and 10 (p - 1)**2 face DOFs,
! - GetNodeNumber and Get give the same DOFs,
! - these DOFs are exactly the DOFs whose node lies on the boundary,
! - each edge and face DOF comes once. A vertex DOF can come more than
!   once, because MeshSelection_%GetNodeNum gives the nodes of each
!   surface,
! - for f = (1 + x + 2y - z)**p each value is f at the node of its DOF,
!   so the edge and face DOFs follow the global numbering,
! - a constant condition gives the constant at every DOF.
!
! The node of each global DOF comes from GetInterpolationPoints and
! FixOrientOfNptrs, as in FEDOF/examples/H1HexLagrange_test_2.F90. Each
! boundary face belongs to one cell, so the face DOFs follow its local
! order; the face orientation is not needed.
!
! Run from this examples directory. The test writes the mesh to
! Get_test_4.h5 and deletes it at the end.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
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
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "Get_test_4.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: c(3) = [1.0_DFP, 2.0_DFP, -1.0_DFP]
TYPE(MSHFile_) :: msh
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_), TARGET :: dom
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP), ALLOCATABLE :: dofCoord(:, :)
INTEGER(I4B) :: p, unitno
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
                       baseInterpolation="Lagrange", &
                       ipType=ipopt%Equidistance)

DO p = 1, 4
  label = "order="//ToString(p)//": "
  CALL fedof%Initiate( &
    order=p, dom=dom, baseContinuity="H1", baseInterpolation="Lagrange", &
    ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], quadratureIsOrder=math%yes, &
    quadratureOrder=[2 * p])
  CALL SetDOFCoord()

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
!                                                                SetDOFCoord
!----------------------------------------------------------------------------

! One node for each global DOF
SUBROUTINE SetDOFCoord()
  CLASS(AbstractFE_), POINTER :: fe
  REAL(DFP) :: xij(3, 8), points(3, 125)
  INTEGER(I4B) :: iel, k, nodes(8), nptrs(125), nv, ncon, nrow, ncol

  IF (ALLOCATED(dofCoord)) DEALLOCATE (dofCoord)
  ALLOCATE (dofCoord(3, fedof%GetTotalDOF()))

  DO iel = 1, mesh%GetTotalElements()
    CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
    fe => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                               opt="V", ans=nodes, tsize=nv)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL fe%GetInterpolationPoints( &
      xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[p], &
      ipType=[ipopt%Equidistance])
    CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                opt="A", ans=nptrs, tsize=ncon)
    CALL fe%FixOrientOfNptrs(nptrs=nptrs, tsize=ncon)
    DO k = 1, ncon
      dofCoord(:, nptrs(k)) = points(:, k)
    END DO
  END DO
  fe => NULL()
END SUBROUTINE SetDOFCoord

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
  REAL(DFP), ALLOCATABLE :: nodalValue(:, :)
  REAL(DFP) :: want, x(3)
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

  total = dbc%GetTotalNodeNum(fedof)
  nvert = boundary%GetTotalNodeNum(dom=dom)
  CALL OK(total .EQ. nvert + 20 * (p - 1) + 10 * (p - 1)**2, &
          label//"GetTotalNodeNum")

  tdof = fedof%GetTotalDOF()
  ! extra space, so that the test does not write out of bounds
  ALLOCATE (nodeNum(total + 100), nodeNum2(total + 100))
  ALLOCATE (nodalValue(total + 100, 1), count(tdof))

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
    IF (.NOT. OnBoundary(dofCoord(:, ii))) THEN
      isok = isok .AND. count(ii) .EQ. 0
    ELSE IF (ii .LE. mesh%GetTotalNodes()) THEN
      isok = isok .AND. count(ii) .GE. 1
    ELSE
      isok = isok .AND. count(ii) .EQ. 1
    END IF
  END DO
  CALL OK(isok, label//"each boundary DOF, each edge and face DOF once")

  isok = .TRUE.
  DO ii = 1, nrow
    x = dofCoord(:, nodeNum2(ii))
    want = 2.5_DFP
    IF (isUserFunction) want = (1.0_DFP + DOT_PRODUCT(c, x))**p
    isok = isok .AND. ABS(nodalValue(ii, 1) - want) .LT. tol
  END DO
  CALL OK(isok, label//"value at the node of each DOF")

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

! Polynomial of degree p, so that the projection is exact
SUBROUTINE BoundaryValue(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = (1.0_DFP + DOT_PRODUCT(c, args(1:3)))**p
END SUBROUTINE BoundaryValue

END PROGRAM main
