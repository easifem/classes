!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill JumpFEWorkData_ for every internal face of a triangle mesh
!
! The solution uses H1 Lagrange of order 2 and the geometry H1 Lagrange of
! order 1 on small_tri3_mesh. For every internal facet element,
! GetJumpFEWorkData_ is called with slavePointMethod 2 and 1. Point q of
! the slave must be the same physical point as point q of the master, with
! the same weight, and both methods must give the same slave shape data.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: JumpFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE ElemData_Class, ONLY: TypeElemDataOpt
USE ElemshapeData_Method, ONLY: GetInterpolation_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE JumpFEWorkData_Method, ONLY: JumpFEWorkDataDeallocate => DEALLOCATE
USE JumpFEWorkData_Method, ONLY: JumpFEWorkDataInitiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: cellMeasure = 1.0_DFP

TYPE(FEDOF_) :: fedof, geofedof
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
TYPE(JumpFEWorkData_) :: jump2, jump1
CLASS(AbstractMesh_), POINTER :: meshptr => NULL()
CLASS(AbstractFE_), POINTER :: feptr => NULL(), geofeptr => NULL()
INTEGER(I4B) :: iface, elementType, tinternal, nm, ns, nips, nns, &
                nrow, ncol, mrow, mcol, tsize
INTEGER(I4B) :: con(100)
REAL(DFP) :: x(3, 50), xi(4, 50), xm(3, 50), xs(3, 50)
LOGICAL(LGT) :: isFE, isCell, isPoint, isWeight, isCon, isMethod, &
                isMeasure

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')
meshptr => dom%GetMeshPointer()
CALL meshptr%InitiateFacetElements()

CALL fedof%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, dom=dom, ipType=quadopt%equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureType=[quadopt%GaussLegendre], &
                    quadratureOrder=[4_I4B], quadratureIsOrder=math%yes)

CALL geofedof%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                       order=1_I4B, dom=dom, ipType=quadopt%equidistance, &
                       quadratureIsHomogeneous=math%yes, &
                       quadratureType=[quadopt%GaussLegendre], &
                       quadratureOrder=[4_I4B], quadratureIsOrder=math%yes)

CALL JumpFEWorkDataInitiate( &
  obj=jump2, maxFeCon=fedof%GetMaxTotalConnectivity(), &
  maxGeoFeCon=geofedof%GetMaxTotalConnectivity())

CALL JumpFEWorkDataInitiate( &
  obj=jump1, maxFeCon=fedof%GetMaxTotalConnectivity(), &
  maxGeoFeCon=geofedof%GetMaxTotalConnectivity(), slavePointMethod=1_I4B)

isFE = math%yes
isCell = math%yes
isPoint = math%yes
isWeight = math%yes
isCon = math%yes
isMethod = math%yes
isMeasure = math%yes
tinternal = 0

faceLoop: DO iface = 1, meshptr%GetTotalFacetElements()
  CALL meshptr%GetFacetParam(facetElement=iface, elementType=elementType)
  IF (elementType .NE. TypeElemDataOpt%internal) CYCLE faceLoop
  tinternal = tinternal + 1

  CALL fedof%GetJumpFEWorkData_( &
    geofedof=geofedof, work=jump2, feptr=feptr, geofeptr=geofeptr, &
    facetElement=iface, masterCellMeasure=cellMeasure, &
    slaveCellMeasure=cellMeasure)

  CALL fedof%GetJumpFEWorkData_( &
    geofedof=geofedof, work=jump1, feptr=feptr, geofeptr=geofeptr, &
    facetElement=iface, masterCellMeasure=cellMeasure, &
    slaveCellMeasure=cellMeasure, x=x, xi=xi)

  isFE = isFE .AND. ASSOCIATED(feptr) .AND. ASSOCIATED(geofeptr)

  isCell = isCell .AND. (jump2%facetElement .EQ. iface) .AND. &
           (jump2%master%globalCell .EQ. &
            meshptr%GetMasterCellNumber(facetElement=iface)) .AND. &
           (jump2%slave%globalCell .EQ. &
            meshptr%GetSlaveCellNumber(facetElement=iface)) .AND. &
           (jump2%slave%localFace .EQ. &
            meshptr%GetLocalFacetID(facetElement=iface, &
                                    isMaster=math%no))

  ! point q of the slave is point q of the master
  CALL GetInterpolation_( &
    obj=jump2%master%geoElemsd, ans=xm, &
    val=jump2%master%xij(1:jump2%master%xij_nrow, &
                         1:jump2%master%xij_ncol), nrow=mrow, ncol=mcol)
  CALL GetInterpolation_( &
    obj=jump2%slave%geoElemsd, ans=xs, &
    val=jump2%slave%xij(1:jump2%slave%xij_nrow, 1:jump2%slave%xij_ncol), &
    nrow=nrow, ncol=ncol)
  isPoint = isPoint .AND. (nrow .EQ. mrow) .AND. (ncol .EQ. mcol) .AND. &
            ALL(ABS(xm(1:mrow, 1:mcol) - xs(1:mrow, 1:mcol)) .LT. tol)

  nips = jump2%master%elemsd%nips
  isWeight = isWeight .AND. (jump2%slave%elemsd%nips .EQ. nips) .AND. &
             ALL(ABS(jump2%slave%elemsd%ws(1:nips) &
                     - jump2%master%elemsd%ws(1:nips)) .LT. tol)

  ! fecon is the connectivity of the master, then of the slave
  nm = jump2%master%fecon_tsize
  ns = jump2%slave%fecon_tsize
  isCon = isCon .AND. (jump2%fecon_tsize .EQ. nm + ns)
  CALL fedof%GetConnectivity_(ans=con, tsize=tsize, opt="A", &
                              globalElement=jump2%master%globalCell, &
                              islocal=math%no)
  isCon = isCon .AND. (tsize .EQ. nm) .AND. &
          ALL(jump2%fecon(1:nm) .EQ. con(1:nm))
  CALL fedof%GetConnectivity_(ans=con, tsize=tsize, opt="A", &
                              globalElement=jump2%slave%globalCell, &
                              islocal=math%no)
  isCon = isCon .AND. (tsize .EQ. ns) .AND. &
          ALL(jump2%fecon(nm + 1:nm + ns) .EQ. con(1:ns))

  ! both methods give the same slave shape functions
  nns = jump2%slave%elemsd%nns
  isMethod = isMethod .AND. (jump1%slave%elemsd%nips .EQ. nips) .AND. &
             ALL(ABS(jump1%slave%elemsd%N(1:nns, 1:nips) &
                     - jump2%slave%elemsd%N(1:nns, 1:nips)) .LT. 1.0E-8_DFP)

  isMeasure = isMeasure .AND. &
              (ABS(jump2%slave%faceMeasure &
                   - jump2%master%faceMeasure) .LE. tol)
END DO faceLoop

CALL OK(tinternal .GT. 0, "the mesh has internal faces")
CALL OK(isFE, "feptr and geofeptr are associated")
CALL OK(isCell, "facet, master and slave numbers")
CALL OK(isPoint, "slave points are the physical points of the master")
CALL OK(isWeight, "slave weights are the weights of the master")
CALL OK(isCon, "fecon is master then slave connectivity")
CALL OK(isMethod, "slavePointMethod 1 and 2 give the same slave data")
CALL OK(isMeasure, "slave faceMeasure is the master faceMeasure")

CALL JumpFEWorkDataDeallocate(jump2)
CALL JumpFEWorkDataDeallocate(jump1)
NULLIFY (feptr, geofeptr, meshptr)
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

END PROGRAM main
