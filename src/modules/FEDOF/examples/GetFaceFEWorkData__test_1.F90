!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill FaceFEWorkData_ for every face of a triangle mesh
!
! The solution uses H1 Lagrange of order 2 and the geometry H1 Lagrange of
! order 1 on small_tri3_mesh. For every face of every cell,
! GetFaceFEWorkData_ must give the same cell data as GetCellFEWorkData_,
! the orientation code of the mesh, and a face measure equal to the length
! of the edge. Face i of a triangle joins vertices i and MOD(i, 3) + 1.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: CellFEWorkData_
USE BaseType, ONLY: FaceFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDeallocate => DEALLOCATE
USE CellFEWorkData_Method, ONLY: CellFEWorkDataInitiate => Initiate
USE ElemshapeData_Method, ONLY: GetSumEffectiveWeight
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataDeallocate => DEALLOCATE
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataInitiate => Initiate
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDOF_) :: fedof, geofedof
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
TYPE(CellFEWorkData_) :: cell
TYPE(FaceFEWorkData_) :: face
CLASS(AbstractMesh_), POINTER :: meshptr => NULL()
CLASS(AbstractFE_), POINTER :: feptr => NULL(), geofeptr => NULL()
INTEGER(I4B) :: iel, iface, telements, nrow, ncol, n
INTEGER(I4B) :: faceOrient(3, 6)
REAL(DFP) :: cellMeasure, edgeLength
LOGICAL(LGT) :: isFE, isCell, isFace, isOrient, isCellMeasure, &
                isFaceMeasure, isNips

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')
meshptr => dom%GetMeshPointer()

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

CALL CellFEWorkDataInitiate( &
  obj=cell, maxFeCon=fedof%GetMaxTotalConnectivity(), &
  maxGeoFeCon=geofedof%GetMaxTotalConnectivity())

CALL FaceFEWorkDataInitiate( &
  obj=face, maxFeCon=fedof%GetMaxTotalConnectivity(), &
  maxGeoFeCon=geofedof%GetMaxTotalConnectivity())

isFE = math%yes
isCell = math%yes
isFace = math%yes
isOrient = math%yes
isCellMeasure = math%yes
isFaceMeasure = math%yes
isNips = math%yes

telements = meshptr%GetTotalElements()

DO iel = 1, telements
  CALL fedof%GetCellFEWorkData_(geofedof=geofedof, work=cell, feptr=feptr, &
                               geofeptr=geofeptr, globalElement=iel, &
                               islocal=math%yes)
  cellMeasure = GetSumEffectiveWeight(cell%elemsd)

  CALL meshptr%GetFaceOrientation(ans=faceOrient, nrow=nrow, ncol=ncol, &
                                  globalElement=iel, islocal=math%yes)

  DO iface = 1, 3
    CALL fedof%GetFaceFEWorkData_( &
      geofedof=geofedof, work=face, feptr=feptr, geofeptr=geofeptr, &
      globalElement=iel, localFaceNumber=iface, cellMeasure=cellMeasure, &
      islocal=math%yes)

    isFE = isFE .AND. ASSOCIATED(feptr) .AND. ASSOCIATED(geofeptr)

    n = cell%fecon_tsize
    isCell = isCell .AND. (face%localCell .EQ. cell%localCell) .AND. &
             (face%globalCell .EQ. cell%globalCell) .AND. &
             (face%elemTopo .EQ. cell%elemTopo) .AND. &
             (face%fecon_tsize .EQ. n) .AND. &
             ALL(face%fecon(1:n) .EQ. cell%fecon(1:n)) .AND. &
             (face%xij_ncol .EQ. cell%xij_ncol) .AND. &
             ALL(ABS(face%xij(1:cell%xij_nrow, 1:cell%xij_ncol) &
                     - cell%xij(1:cell%xij_nrow, 1:cell%xij_ncol)) &
                 .LT. tol)

    isFace = isFace .AND. (face%localFace .EQ. iface)

    isOrient = isOrient .AND. (face%faceOrient_tsize .EQ. nrow) .AND. &
               ALL(face%faceOrient(1:nrow) .EQ. faceOrient(1:nrow, iface))

    isCellMeasure = isCellMeasure .AND. &
                    (ABS(face%cellMeasure - cellMeasure) .LE. tol)

    ! face iface joins vertices iface and MOD(iface, 3) + 1
    edgeLength = NORM2(cell%xij(1:2, MOD(iface, 3) + 1) &
                       - cell%xij(1:2, iface))
    isFaceMeasure = isFaceMeasure .AND. &
                    (ABS(face%faceMeasure - edgeLength) .LE. &
                     tol * edgeLength)

    ! the cell data is at the quadrature points of the face
    isNips = isNips .AND. (face%elemsd%nips .EQ. face%facetElemsd%nips)
  END DO
END DO

CALL OK(isFE, "feptr and geofeptr are associated")
CALL OK(isCell, "cell data equals GetCellFEWorkData_")
CALL OK(isFace, "localFace is localFaceNumber")
CALL OK(isOrient, "faceOrient is the orientation code of the mesh")
CALL OK(isCellMeasure, "cellMeasure is the argument")
CALL OK(isFaceMeasure, "face measure equals the length of the edge")
CALL OK(isNips, "elemsd%nips equals facetElemsd%nips")

CALL CellFEWorkDataDeallocate(cell)
CALL FaceFEWorkDataDeallocate(face)
NULLIFY (feptr, geofeptr, meshptr)
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

END PROGRAM main
