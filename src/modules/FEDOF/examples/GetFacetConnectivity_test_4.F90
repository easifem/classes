!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Facet DOFs of 3D cells follow the face functions
!
! `GetFacetConnectivity_` lists the DOFs of a face, and the finite element
! gives the functions of that face. DOF k of the list must belong to face
! function k. The test finds the DOF in the list of the cell, and compares
! the face function with the cell function of that DOF at the quadrature
! points of the face. It checks every face of every cell, and also:
!
! - the list has as many DOFs as the face has functions;
! - every DOF of the list belongs to the cell.
!
! The meshes are a box of Hexahedron8 cells and a cube of Tetrahedron4
! cells. Both the hierarchical and the Lagrange basis have the orders 1
! to 4. From order 3 the edges and faces of the Lagrange basis have more
! than one interior function, so their order matters.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
CHARACTER(*), PARAMETER :: h5name = "GetFacetConnectivity_test_4.h5"
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)

DO order = 1, 4
  CALL CheckMesh("h1_hex8_box", 6_I4B, "Hierarchical", order)
  CALL CheckMesh("h1_tet4_cube", 4_I4B, "Hierarchical", order)
END DO

DO order = 1, 4
  CALL CheckMesh("h1_hex8_box", 6_I4B, "Lagrange", order)
  CALL CheckMesh("h1_tet4_cube", 4_I4B, "Lagrange", order)
END DO

CONTAINS

SUBROUTINE CheckMesh(fixture, tFacets, family, order)
  CHARACTER(*), INTENT(IN) :: fixture, family
  INTEGER(I4B), INTENT(IN) :: tFacets, order
  TYPE(FEDOF_) :: obj, geofedof
  TYPE(FEDomain_), TARGET :: dom
  TYPE(HDF5File_) :: meshfile
  TYPE(MSHFile_) :: mshfile
  TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
  TYPE(QuadraturePoint_) :: quad, facetQuad
  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  REAL(DFP) :: xij(3, 8)
  INTEGER(I4B) :: cellCon(200), facetCon(200), tCell, tFacet, iel, iface, &
                  ii, jj, nrow, ncol, unitno
  LOGICAL(LGT) :: isSize, isCell, isFunc
  CHARACTER(:), ALLOCATABLE :: msg

  CALL mshfile%Initiate(filename="./fixtures/"//fixture//".msh.txt", &
                        STATUS="OLD", ACTION="READ")
  CALL mshfile%OPEN()
  CALL mshfile%READ()
  CALL meshfile%Initiate(filename=h5name, mode="NEW")
  CALL meshfile%SetOverwriteStat(.TRUE.)
  CALL meshfile%OPEN()
  CALL mshfile%Export(hdf5=meshfile, group="")
  CALL mshfile%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
  mesh => dom%GetMeshPointer()

  CALL obj%Initiate(order=order, dom=dom, baseContinuity="H1", &
                    baseInterpolation=family, &
                    ipType=TypeInterpolationOpt%Equidistance)
  CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Lagrange", &
                         ipType=TypeInterpolationOpt%Equidistance)

  isSize = math%yes
  isCell = math%yes
  isFunc = math%yes

  DO iel = 1, mesh%GetTotalElements()
    CALL obj%SetFE(globalElement=iel, islocal=math%yes)
    feptr => obj%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
    geofeptr => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           islocal=math%yes, globalElement=iel)
    CALL obj%GetConnectivity_(ans=cellCon, tsize=tCell, opt="All", &
                              globalElement=iel, islocal=math%yes)

    DO iface = 1, tFacets
      CALL obj%GetFacetConnectivity_(ans=facetCon, tsize=tFacet, &
                                     globalElement=iel, islocal=math%yes, &
                                     localFaceNumber=iface)
      CALL feptr%GetGlobalFacetElemShapeData2( &
        geofeptr=geofeptr, elemsd=elemsd, facetElemsd=facetElemsd, &
        geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
        localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)

      isSize = isSize .AND. (tFacet .EQ. facetElemsd%nns)

      DO ii = 1, tFacet
        jj = FINDLOC(cellCon(1:tCell), facetCon(ii), DIM=1)
        isCell = isCell .AND. (jj .GT. 0)
        IF (jj .EQ. 0 .OR. ii .GT. facetElemsd%nns) CYCLE
        isFunc = isFunc .AND. &
                 ALL(ABS(elemsd%N(jj, 1:facetElemsd%nips) &
                         - facetElemsd%N(ii, 1:facetElemsd%nips)) .LT. tol)
      END DO
    END DO
  END DO

  msg = fixture//" "//family//" "//ToString(order)//": "
  CALL OK(isSize, msg//"one DOF for each face function")
  CALL OK(isCell, msg//"facet DOFs belong to the cell")
  CALL OK(isFunc, msg//"face function k belongs to DOF k")

  mesh => NULL()
  feptr => NULL()
  geofeptr => NULL()
  CALL obj%DEALLOCATE()
  CALL geofedof%DEALLOCATE()
  CALL dom%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
  OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE CheckMesh
END PROGRAM main
