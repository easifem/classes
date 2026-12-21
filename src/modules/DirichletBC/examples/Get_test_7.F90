!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Boundary DOFs of a Dirichlet BC in a broken space on 3D meshes
!
! In a broken space every cell owns its DOFs, so the vertices, edges and
! faces of the mesh own no DOF. The boundary condition must then use the
! DOFs of the boundary cells. This is issue #724.
!
! The fixtures are unit cubes: h1_hex8_box.msh.txt has two Hexahedron8
! elements, h1_tet4_cube.msh.txt has six Tetrahedron4 elements. The
! condition acts on surfaces 1 to 6, the complete boundary: 10
! quadrangles or 12 triangles. The test uses Lagrange and Hierarchical
! bases, and orders 1 to 4. It checks that:
!
! - GetTotalNodeNum gives (p + 1)**2 DOFs for each quadrangle and
!   (p + 1)(p + 2)/2 DOFs for each triangle,
! - GetNodeNumber gives valid DOFs, and the same DOFs as Get,
! - the trace on each boundary face is the boundary value. All other DOFs
!   of the cell are set to a wrong value first, so a missing DOF, or a
!   DOF in the wrong position, changes the trace,
! - order 0 has no DOF on the boundary,
! - for order 1, Get with a time FEDOF gives the DOFs of Get without it,
!   and the value of the condition at both time DOFs, also in a
!   continuous space.
!
! Run from this examples directory. The test writes the meshes to
! Get_test_7.h5 and deletes it at the end.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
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
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "Get_test_7.h5"
CHARACTER(20), PARAMETER :: meshes(2) = &
                            ["h1_hex8_box.msh.txt ", "h1_tet4_cube.msh.txt"]
CHARACTER(12), PARAMETER :: bases(2) = ["Lagrange    ", "Hierarchical"]
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP, wrong = 77.0_DFP

TYPE(MSHFile_) :: msh
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
TYPE(TimeFEDOF_) :: timefedof
INTEGER(I4B) :: imesh, ibase, order, unitno, tface
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

funcptr => BoundaryValue

CALL timefedof%Initiate( &
  order=1_I4B, baseContinuity="H1", baseInterpolation="Lagrange", &
  ipType=ipopt%Equidistance, quadratureType=quadopt%GaussLegendre)

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=2, meshID=[1, 2, 3, 4, 5, 6])
CALL boundary%Set()

DO imesh = 1, SIZE(meshes)
  CALL msh%Initiate(filename="./fixtures/"//TRIM(meshes(imesh)), &
                    status="OLD", action="READ")
  CALL msh%OPEN()
  CALL msh%READ()
  CALL meshfile%Initiate(filename=h5name, mode="NEW")
  CALL meshfile%SetOverwriteStat(.TRUE.)
  CALL meshfile%OPEN()
  CALL msh%Export(hdf5=meshfile, group="")
  CALL msh%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
  CALL meshfile%DEALLOCATE()
  DO ibase = 1, SIZE(bases)
    DO order = 1, 4
      label = TRIM(meshes(imesh))//" "//TRIM(bases(ibase))//" order="// &
              ToString(order)//": "
      CALL InitiateFEDOF(order=order, base=TRIM(bases(ibase)), &
                         isBrokenSpace=math%yes)

      ! DOFs of one boundary face
      tface = (order + 1)**2
      IF (imesh .EQ. 2) tface = (order + 1) * (order + 2) / 2

      ! Test 1: user function
      CALL TestBC(isUserFunction=math%yes, label=label//"function: ")

      ! Test 2: constant value
      CALL TestBC(isUserFunction=math%no, label=label//"constant: ")
    END DO
  END DO

  ! Test 3: order 0 has no DOF on the boundary
  BLOCK
    TYPE(DirichletBC_) :: dbc
    INTEGER(I4B) :: nodeNum(100), tsize, i1, i2, i3
    CALL InitiateFEDOF(order=0_I4B, base="Lagrange", &
                       isBrokenSpace=math%yes)
    CALL dbc%Initiate(boundary=boundary, dom=dom, &
                      nodalValueType=fevaropt%constant)
    CALL OK(dbc%GetTotalNodeNum(fedof) .EQ. 0, "order=0: GetTotalNodeNum")
    CALL dbc%GetNodeNumber(fedof=fedof, nodeNum=nodeNum, tsize=tsize, &
                           iNodeOnNode=i1, iNodeOnFace=i2, iNodeOnEdge=i3)
    CALL OK(tsize .EQ. 0, "order=0: GetNodeNumber")
    CALL dbc%DEALLOCATE()
  END BLOCK

  ! Test 4: Get with a time FEDOF, order 1
  CALL InitiateFEDOF(order=1_I4B, base="Lagrange", isBrokenSpace=math%yes)
  CALL TestTimeBC(label=TRIM(meshes(imesh))//" broken, time: ")
  CALL InitiateFEDOF(order=1_I4B, base="Lagrange", isBrokenSpace=math%no)
  CALL TestTimeBC(label=TRIM(meshes(imesh))//" continuous, time: ")

  CALL fedof%DEALLOCATE()
  CALL geofedof%DEALLOCATE()
  CALL dom%DEALLOCATE()
END DO

CALL timefedof%DEALLOCATE()
CALL boundary%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACTION="READ")
CLOSE (unitno, STATUS="DELETE")

CONTAINS

!----------------------------------------------------------------------------
!                                                             InitiateFEDOF
!----------------------------------------------------------------------------

SUBROUTINE InitiateFEDOF(order, base, isBrokenSpace)
  INTEGER(I4B), INTENT(IN) :: order
  CHARACTER(*), INTENT(IN) :: base
  LOGICAL(LGT), INTENT(IN) :: isBrokenSpace

  ! The two spaces must use the same reference element. The hierarchical
  ! tetrahedron does not use the one of the Lagrange tetrahedron.
  CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation=base, &
                         ipType=ipopt%Equidistance)
  CALL fedof%Initiate( &
    order=order, dom=dom, baseContinuity="H1", baseInterpolation=base, &
    isBrokenSpace=isBrokenSpace, ipType=ipopt%Equidistance, &
    quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], &
    quadratureIsOrder=math%yes, quadratureOrder=[8_I4B])
END SUBROUTINE InitiateFEDOF

!----------------------------------------------------------------------------
!                                                                     TestBC
!----------------------------------------------------------------------------

SUBROUTINE TestBC(isUserFunction, label)
  LOGICAL(LGT), INTENT(IN) :: isUserFunction
  CHARACTER(*), INTENT(IN) :: label

  TYPE(DirichletBC_) :: dbc
  TYPE(UserFunction_), POINTER :: func
  !! dbc frees it
  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
  TYPE(QuadraturePoint_) :: quad, facetQuad
  INTEGER(I4B), ALLOCATABLE :: nodeNum(:), nodeNum2(:), con(:)
  REAL(DFP), ALLOCATABLE :: nodalValue(:, :), sol(:)
  REAL(DFP) :: xij(3, 8), args(4), want, maxError
  INTEGER(I4B) :: total, nrow, ncol, tsize, i1, i2, i3, ii, ips, iel, &
                  iface, tcon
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
  CALL OK(total .EQ. tface * dbc%GetTotalElemToFace(), &
          label//"GetTotalNodeNum")

  ! extra space, so that the test does not write out of bounds
  ALLOCATE (nodeNum(total + 100), nodeNum2(total + 100))
  ALLOCATE (nodalValue(total + 100, 1), sol(fedof%GetTotalDOF()))
  ALLOCATE (con(fedof%GetMaxTotalConnectivity()))

  CALL dbc%GetNodeNumber(fedof=fedof, nodeNum=nodeNum, tsize=tsize, &
                         iNodeOnNode=i1, iNodeOnFace=i2, iNodeOnEdge=i3)
  CALL OK(tsize .EQ. total, label//"GetNodeNumber: size")

  CALL dbc%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum2, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. total .AND. ncol .EQ. 1, label//"Get: size")

  isok = nrow .EQ. tsize
  IF (isok) isok = ALL(nodeNum(1:nrow) .EQ. nodeNum2(1:nrow))
  CALL OK(isok, label//"GetNodeNumber and Get give the same DOFs")

  isok = ALL(nodeNum2(1:nrow) .GE. 1) .AND. &
         ALL(nodeNum2(1:nrow) .LE. SIZE(sol))
  CALL OK(isok, label//"DOFs are valid")
  IF (.NOT. isok) RETURN

  sol = wrong
  DO ii = 1, nrow
    sol(nodeNum2(ii)) = nodalValue(ii, 1)
  END DO

  mesh => dom%GetMeshPointer()
  maxError = 0.0_DFP
  args = 0.0_DFP
  DO ii = 1, dbc%GetTotalElemToFace()
    CALL dbc%GetElemToFace(indx=ii, localCellNumber=iel, &
                           localFaceNumber=iface)
    CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
    feptr => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
    geofeptr => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=i1, ncol=i2, &
                           globalElement=iel, islocal=math%yes)
    CALL feptr%GetGlobalFacetElemShapeData2( &
      geofeptr=geofeptr, elemsd=elemsd, facetElemsd=facetElemsd, &
      geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
      localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)
    CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                opt="A", ans=con, tsize=tcon)
    DO ips = 1, facetElemsd%nips
      want = 2.5_DFP
      IF (isUserFunction) THEN
        args(1:3) = facetElemsd%coord(1:3, ips)
        CALL BoundaryValue(args, 4_I4B, want)
      END IF
      maxError = MAX(maxError, ABS(want - DOT_PRODUCT( &
                                   elemsd%N(1:tcon, ips), sol(con(1:tcon)))))
    END DO
  END DO
  CALL OK(maxError .LT. tol, label//"trace on the boundary")

  CALL dbc%DEALLOCATE()
END SUBROUTINE TestBC

!----------------------------------------------------------------------------
!                                                              BoundaryValue
!----------------------------------------------------------------------------

! Polynomial of degree `order`, so that the trace is exact
SUBROUTINE BoundaryValue(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans

  ans = (1.0_DFP + 0.5_DFP * args(1) + args(2) - 0.5_DFP * args(3))**order
END SUBROUTINE BoundaryValue

!----------------------------------------------------------------------------
!                                                                TestTimeBC
!----------------------------------------------------------------------------

! Constant condition with a time FEDOF of order 1
SUBROUTINE TestTimeBC(label)
  CHARACTER(*), INTENT(IN) :: label

  TYPE(DirichletBC_) :: dbc
  INTEGER(I4B) :: nodeNum(200), nodeNum2(200), nrow, ncol, nrow2, ncol2
  REAL(DFP) :: nodalValue(200, 4)
  LOGICAL(LGT) :: isok

  CALL dbc%Initiate(boundary=boundary, dom=dom, &
                    nodalValueType=fevaropt%constant)
  CALL dbc%Set(constantNodalValue=2.5_DFP)

  CALL dbc%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  nodalValue = 0.0_DFP
  CALL dbc%Get(fedof=fedof, geofedof=geofedof, timefedof=timefedof, &
               nodeNum=nodeNum2, nodalValue=nodalValue, nrow=nrow2, &
               ncol=ncol2, times=[0.0_DFP, 1.0_DFP])

  isok = nrow .GT. 0 .AND. nrow2 .EQ. nrow .AND. ncol2 .EQ. 2
  CALL OK(isok, label//"size")
  IF (isok) isok = ALL(nodeNum(1:nrow) .EQ. nodeNum2(1:nrow))
  CALL OK(isok, label//"same DOFs")
  isok = ALL(ABS(nodalValue(1:nrow, 1:2) - 2.5_DFP) .LT. tol)
  CALL OK(isok, label//"values")
  CALL dbc%DEALLOCATE()
END SUBROUTINE TestTimeBC

END PROGRAM main
