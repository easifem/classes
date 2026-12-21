!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Element data of the boundary faces
!
! `AbstractBC_` is abstract, so the test uses its child `NeumannBC_`.
!
! square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells. The boundary is line 1, the bottom edge, with nodes 1 (0, 0),
! 5 (5, 0) and 2 (10, 0): two faces of length 5. The variable is H1
! Lagrange of order 2, the geometry is of order 1.
!
! For each boundary face the test calls GetFacetData and checks that:
!
! - the cell connectivities have 9 (variable) and 4 (geometry) entries,
!   and are those of the cell given by GetElemToFace,
! - the facet connectivity of the geometry has two nodes at y = 0,
! - xij holds the coordinates of the four nodes,
! - the weights times the Jacobian add up to the length of the face, and
!   the points lie on the bottom edge,
! - the shape functions of the variable add up to one at each point.
!
! The integral of x over both faces is 50.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE NeumannBC_Class, ONLY: NeumannBC_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
TYPE(NeumannBC_) :: obj
CLASS(AbstractMesh_), POINTER :: mesh
TYPE(QuadraturePoint_) :: quad, facetQuad
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
INTEGER(I4B) :: indx, cellCon(30), geoCellCon(30), geoFacetCon(30), &
                tCellCon, tGeoCellCon, tGeoFacetCon, nrow, ncol, iel, &
                iface, con(30), tcon, ii, nns
REAL(DFP) :: xij(3, 8), wt, length, integral, x(3), want(3, 8)
LOGICAL(LGT) :: isok
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()
mesh => dom%GetMeshPointer()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=ipopt%Equidistance)
CALL fedof%Initiate( &
  order=2_I4B, dom=dom, baseContinuity="H1", baseInterpolation="Lagrange", &
  ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
  quadratureType=[quadopt%GaussLegendre], quadratureIsOrder=math%yes, &
  quadratureOrder=[4_I4B])

CALL obj%Initiate(boundary=boundary, dom=dom)
CALL obj%SetElemToLocalBoundary()
CALL OK(obj%GetTotalElemToFace() .EQ. 2, "two boundary faces")

integral = 0.0_DFP

DO indx = 1, obj%GetTotalElemToFace()
  label = "face "//ToString(indx)//": "

  CALL obj%GetFacetData( &
    mesh=mesh, fedof=fedof, geofedof=geofedof, indx=indx, cellCon=cellCon, &
    tCellCon=tCellCon, geoCellCon=geoCellCon, tGeoCellCon=tGeoCellCon, &
    geoFacetCon=geoFacetCon, tGeoFacetCon=tGeoFacetCon, quad=quad, &
    facetQuad=facetQuad, elemsd=elemsd, facetElemsd=facetElemsd, &
    geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, xij=xij, &
    xij_i=nrow, xij_j=ncol)

  CALL obj%GetElemToFace(indx=indx, localCellNumber=iel, &
                         localFaceNumber=iface)

  ! Test 1: connectivity of the variable and the geometry
  CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                              opt="A", ans=con, tsize=tcon)
  isok = tCellCon .EQ. 9 .AND. tcon .EQ. 9
  IF (isok) isok = ALL(cellCon(1:9) .EQ. con(1:9))
  CALL OK(isok, label//"cellCon")

  CALL geofedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                 opt="A", ans=con, tsize=tcon)
  isok = tGeoCellCon .EQ. 4 .AND. tcon .EQ. 4
  IF (isok) isok = ALL(geoCellCon(1:4) .EQ. con(1:4))
  CALL OK(isok, label//"geoCellCon")

  ! Test 2: coordinates of the cell and nodes of the face
  CALL mesh%GetNodeCoord(nodeCoord=want, nrow=ii, ncol=tcon, &
                         globalElement=iel, islocal=math%yes)
  isok = nrow .EQ. ii .AND. ncol .EQ. 4 .AND. tcon .EQ. 4
  IF (isok) isok = ALL(ABS(xij(1:nrow, 1:4) - want(1:nrow, 1:4)) .LT. tol)
  CALL OK(isok, label//"xij")

  CALL OK(tGeoFacetCon .EQ. 2, label//"geoFacetCon has two nodes")
  DO ii = 1, tGeoFacetCon
    x = 1.0_DFP
    CALL mesh%GetNodeCoord(nodeCoord=x, tsize=tcon, &
                           globalNode=geoFacetCon(ii), islocal=math%yes)
    CALL OK(ABS(x(2)) .LT. tol, label//"node of the face has y = 0")
  END DO

  ! Test 3: shape data of the face
  length = 0.0_DFP
  isok = facetElemsd%nips .GT. 0
  nns = facetElemsd%nns
  DO ii = 1, facetElemsd%nips
    wt = facetElemsd%js(ii) * facetElemsd%ws(ii)
    length = length + wt
    integral = integral + wt * facetElemsd%coord(1, ii)
    isok = isok .AND. ABS(facetElemsd%coord(2, ii)) .LT. tol
    isok = isok .AND. &
           ABS(SUM(facetElemsd%N(1:nns, ii)) - 1.0_DFP) .LT. tol
    isok = isok .AND. ABS(SUM(elemsd%N(1:9, ii)) - 1.0_DFP) .LT. tol
  END DO
  CALL OK(isok, label//"points at y = 0, partition of unity")
  CALL OK(ABS(length - 5.0_DFP) .LT. tol, label//"length is 5")
END DO

! Test 4: integral of x over the bottom edge
CALL OK(ABS(integral - 50.0_DFP) .LT. tol, "integral of x is 50")

mesh => NULL()
CALL obj%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
