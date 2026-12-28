!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill CellFEWorkData_ for every cell of a triangle mesh
!
! The solution uses H1 Lagrange of order 2 and the geometry H1 Lagrange of
! order 1 on small_tri3_mesh. For every cell, GetCellFEWorkData_ must give
! the same numbers, connectivity and coordinates as the direct calls, and
! the cell measure from elemsd must equal the area of the triangle.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: CellFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDeallocate => DEALLOCATE
USE CellFEWorkData_Method, ONLY: CellFEWorkDataInitiate => Initiate
USE ElemshapeData_Method, ONLY: GetSumEffectiveWeight
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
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
TYPE(CellFEWorkData_) :: work
CLASS(AbstractMesh_), POINTER :: meshptr => NULL()
CLASS(AbstractFE_), POINTER :: feptr => NULL(), geofeptr => NULL()
INTEGER(I4B) :: iel, telements, tsize, nrow, ncol
INTEGER(I4B) :: con(100)
REAL(DFP) :: xij(3, 20), area, measure
LOGICAL(LGT) :: isNumber, isCon, isXij, isSize, isNns, isMeasure, isFE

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
  obj=work, maxFeCon=fedof%GetMaxTotalConnectivity(), &
  maxGeoFeCon=geofedof%GetMaxTotalConnectivity())

isNumber = math%yes
isCon = math%yes
isXij = math%yes
isSize = math%yes
isNns = math%yes
isMeasure = math%yes
isFE = math%yes

telements = meshptr%GetTotalElements()

DO iel = 1, telements
  CALL fedof%GetCellFEWorkData_(geofedof=geofedof, work=work, feptr=feptr, &
                               geofeptr=geofeptr, globalElement=iel, &
                               islocal=math%yes)

  isFE = isFE .AND. ASSOCIATED(feptr) .AND. ASSOCIATED(geofeptr)

  isNumber = isNumber .AND. (work%localCell .EQ. iel) .AND. &
             (work%globalCell .EQ. &
              meshptr%GetGlobalElemNumber(LocalElement=iel))

  CALL fedof%GetConnectivity_(ans=con, tsize=tsize, opt="A", &
                              globalElement=iel, islocal=math%yes)
  isCon = isCon .AND. (tsize .EQ. work%fecon_tsize) .AND. &
          ALL(con(1:tsize) .EQ. work%fecon(1:tsize))

  CALL meshptr%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                            globalElement=iel, islocal=math%yes)
  isXij = isXij .AND. (nrow .EQ. work%xij_nrow) .AND. &
          (ncol .EQ. work%xij_ncol) .AND. &
          ALL(ABS(xij(1:nrow, 1:ncol) &
                  - work%xij(1:nrow, 1:ncol)) .LT. tol)

  ! the geometry has one node per column of xij
  isSize = isSize .AND. (work%xij_ncol .EQ. work%geofecon_tsize)

  isNns = isNns .AND. (work%elemsd%nns .EQ. work%fecon_tsize)

  area = 0.5_DFP * ABS((xij(1, 2) - xij(1, 1)) * (xij(2, 3) - xij(2, 1)) &
                       - (xij(1, 3) - xij(1, 1)) * (xij(2, 2) - xij(2, 1)))
  measure = GetSumEffectiveWeight(work%elemsd)
  isMeasure = isMeasure .AND. (ABS(measure - area) .LE. tol * area)
END DO

CALL OK(isFE, "feptr and geofeptr are associated")
CALL OK(isNumber, "localCell and globalCell")
CALL OK(isCon, "fecon is the connectivity of fedof")
CALL OK(isXij, "xij is the node coordinates of the cell")
CALL OK(isSize, "xij_ncol equals geofecon_tsize")
CALL OK(isNns, "elemsd%nns equals fecon_tsize")
CALL OK(isMeasure, "cell measure equals the area of the triangle")
CALL OK(work%order_tsize .GE. 1 .AND. work%order(1) .EQ. 2, &
        "order of the cell is 2")

CALL CellFEWorkDataDeallocate(work)
NULLIFY (feptr, geofeptr, meshptr)
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

END PROGRAM main
