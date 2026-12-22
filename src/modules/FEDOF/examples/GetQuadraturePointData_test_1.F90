!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Get the coordinates and weights of all quadrature points
!
! The meshes are the unit square with triangles, the rectangle 2 x 1 with
! quadrangles, and the unit cube with hexahedra and with tetrahedra. The
! local element iel has the order 1 + MOD(iel - 1, 3), so elements of one
! mesh have different numbers of points.
!
! - nips is equal to GetTotalQuadraturePoints of each element.
! - The sum of the weights is the area or the volume.
! - The integrals of x and of x * y have their exact values.
! - The columns without a point are zero.
! - The coordinates are the same without the argument weight.
! - An inactive element has no points.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! CheckMesh(fixture, name, measure, integral of x, integral of x * y)
CALL CheckMesh("h1_two_triangles", "Triangle", 1.0_DFP, 0.5_DFP, 0.25_DFP)
CALL CheckMesh("h1_two_quads", "Quadrangle", 2.0_DFP, 2.0_DFP, 1.0_DFP)
CALL CheckMesh("h1_hex8_box", "Hexahedron", 1.0_DFP, 0.5_DFP, 0.25_DFP)
CALL CheckMesh("h1_tet4_cube", "Tetrahedron", 1.0_DFP, 0.5_DFP, 0.25_DFP)

! Local element 1 is inactive; the other quadrangle has the area 1
CALL CheckInactive()

CONTAINS

!----------------------------------------------------------------------------
!                                                                InitiateDom
!----------------------------------------------------------------------------

! Makes the HDF5 file of a fixture and initiates the domain
SUBROUTINE InitiateDom(fixture, meshfile, dom)
  CHARACTER(*), INTENT(IN) :: fixture
  !! name of the fixture without the extension
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file, open on return
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  !! domain

  TYPE(MSHFile_) :: mshFile

  CALL mshFile%Initiate(filename="./fixtures/"//fixture//".msh.txt", &
                        STATUS="OLD", ACTION="READ")
  CALL mshFile%OPEN()
  CALL mshFile%READ()
  CALL meshfile%Initiate(filename="GetQuadraturePointData_test_1.h5", &
                         mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL mshFile%Export(hdf5=meshfile, group="")
  CALL mshFile%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
END SUBROUTINE InitiateDom

!----------------------------------------------------------------------------
!                                                              InitiateFEDOF
!----------------------------------------------------------------------------

! Initiates the FEDOF with different orders and the one of the geometry
SUBROUTINE InitiateFEDOF(dom, tcell, obj, geo)
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  !! domain
  INTEGER(I4B), INTENT(IN) :: tcell
  !! number of elements
  TYPE(FEDOF_), INTENT(INOUT) :: obj, geo
  !! FEDOF of the solution and of the geometry

  INTEGER(I4B) :: order(tcell), iel

  order = [(1 + MOD(iel - 1, 3), iel=1, tcell)]
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchical", &
                    order=order, dom=dom, islocal=math%yes)
  CALL geo%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1, dom=dom, ipType=ipopt%Equidistance)
END SUBROUTINE InitiateFEDOF

!----------------------------------------------------------------------------
!                                                                  CheckMesh
!----------------------------------------------------------------------------

SUBROUTINE CheckMesh(fixture, name, measure, intX, intXY)
  CHARACTER(*), INTENT(IN) :: fixture
  !! name of the mesh fixture
  CHARACTER(*), INTENT(IN) :: name
  !! name of the element, used in the messages
  REAL(DFP), INTENT(IN) :: measure
  !! area or volume of the mesh
  REAL(DFP), INTENT(IN) :: intX, intXY
  !! integrals of x and of x * y over the mesh

  TYPE(HDF5File_) :: meshfile
  TYPE(FEDomain_) :: dom
  TYPE(FEDOF_) :: obj, geo
  CLASS(AbstractMesh_), POINTER :: meshptr
  REAL(DFP), ALLOCATABLE :: coord(:, :, :), coord2(:, :, :), weight(:, :)
  INTEGER(I4B), ALLOCATABLE :: nips(:), nips2(:)
  INTEGER(I4B) :: iel, tcell, maxNips, want
  LOGICAL :: isNips, isZero

  CALL InitiateDom(fixture, meshfile, dom)
  meshptr => dom%GetMeshPointer()
  tcell = meshptr%GetTotalElements()
  CALL InitiateFEDOF(dom, tcell, obj, geo)

  maxNips = obj%GetMaxTotalQuadraturePoints()
  ALLOCATE (coord(3, maxNips, tcell), coord2(3, maxNips, tcell), &
            weight(maxNips, tcell), nips(tcell), nips2(tcell))
  coord = -9.0_DFP
  coord2 = -9.0_DFP
  weight = -9.0_DFP

  CALL obj%GetQuadraturePointData_(geofedof=geo, coord=coord, nips=nips, &
                                   weight=weight)

  isNips = math%yes
  isZero = math%yes
  DO iel = 1, tcell
    want = obj%GetTotalQuadraturePoints(globalElement=iel, islocal=math%yes)
    isNips = isNips .AND. nips(iel) .EQ. want
    isZero = isZero .AND. &
             ALL(ABS(coord(:, nips(iel) + 1:, iel)) .LT. tol) .AND. &
             ALL(ABS(weight(nips(iel) + 1:, iel)) .LT. tol)
  END DO

  CALL OK(isNips, name//": nips")
  CALL OK(isZero, name//": columns without a point are zero")
  CALL OK(MINVAL(nips) .LT. MAXVAL(nips), name//": nips differ")
  CALL OK(ABS(SUM(weight) - measure) .LT. tol, name//": sum of weights")
  CALL OK(ABS(SUM(weight * coord(1, :, :)) - intX) .LT. tol, &
          name//": integral of x")
  CALL OK(ABS(SUM(weight * coord(1, :, :) * coord(2, :, :)) - intXY) &
          .LT. tol, name//": integral of x * y")

  CALL obj%GetQuadraturePointData_(geofedof=geo, coord=coord2, nips=nips2)
  CALL OK(ALL(ABS(coord2 - coord) .LT. tol) .AND. ALL(nips2 .EQ. nips), &
          name//": without weight")

  CALL obj%DEALLOCATE()
  CALL geo%DEALLOCATE()
  CALL dom%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END SUBROUTINE CheckMesh

!----------------------------------------------------------------------------
!                                                              CheckInactive
!----------------------------------------------------------------------------

SUBROUTINE CheckInactive()
  TYPE(HDF5File_) :: meshfile
  TYPE(FEDomain_) :: dom
  TYPE(FEDOF_) :: obj, geo
  CLASS(AbstractMesh_), POINTER :: meshptr
  TYPE(Elemdata_), POINTER :: elemptr
  REAL(DFP), ALLOCATABLE :: coord(:, :, :), weight(:, :)
  INTEGER(I4B) :: nips(2), maxNips

  CALL InitiateDom("h1_two_quads", meshfile, dom)
  meshptr => dom%GetMeshPointer()
  elemptr => meshptr%GetElemDataPointer(globalElement=1, islocal=math%yes)
  CALL Elemdata_Set(obj=elemptr, isActive=math%no)
  CALL InitiateFEDOF(dom, 2, obj, geo)

  maxNips = obj%GetMaxTotalQuadraturePoints()
  ALLOCATE (coord(3, maxNips, 2), weight(maxNips, 2))
  coord = -9.0_DFP
  weight = -9.0_DFP
  CALL obj%GetQuadraturePointData_(geofedof=geo, coord=coord, nips=nips, &
                                   weight=weight)

  CALL OK(nips(1) .EQ. 0 .AND. nips(2) .GT. 0, "Inactive element: nips")
  CALL OK(ALL(ABS(coord(:, :, 1)) .LT. tol) .AND. &
          ALL(ABS(weight(:, 1)) .LT. tol), "Inactive element: zero columns")
  CALL OK(ABS(SUM(weight) - 1.0_DFP) .LT. tol, &
          "Inactive element: sum of weights")

  CALL obj%DEALLOCATE()
  CALL geo%DEALLOCATE()
  CALL dom%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END SUBROUTINE CheckInactive

END PROGRAM main
