!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write quadrature data of a mesh as cell data and as point cloud
!
! The mesh is a box of hexahedra, and its local element 1 is inactive.
! The tensor at a quadrature point is step * [x, y, z, 1, 2, 3]. It is
! linear, so its volume average is the value at the centre of the element.
!
! The files can be opened in ParaView:
!
! - WriteQuadratureCellData_test_1.vtkhdf has the cell data.
! - WriteQuadratureCellData_test_1_quad.vtkhdf has the point cloud.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE QuadratureDataUtility, ONLY: WriteQuadratureCellData
USE QuadratureDataUtility, ONLY: WriteQuadraturePointData
USE QuadratureDataUtility, ONLY: WriteQuadraturePointGrid
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: prefix = "WriteQuadratureCellData_test_1"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(MSHFile_) :: mshFile
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: fedof, geofedof
TYPE(VtkHDF5File_) :: vtk, cloud
CLASS(AbstractMesh_), POINTER :: meshptr
TYPE(Elemdata_), POINTER :: elemptr
REAL(DFP), ALLOCATABLE :: coord(:, :, :), weight(:, :), val(:, :, :), &
                          points(:, :), vals(:, :), centre(:, :)
INTEGER(I4B), ALLOCATABLE :: nips(:), connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)
INTEGER(I4B) :: nelem, maxNips, step, iel, ips, icell, tcells
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

! The mesh; local element 1 is inactive
CALL mshFile%Initiate(filename="./fixtures/h1_hex8_box.msh.txt", &
                      STATUS="OLD", ACTION="READ")
CALL mshFile%OPEN()
CALL mshFile%READ()
CALL meshfile%Initiate(filename=prefix//".h5", mode="NEW")
CALL meshfile%SetOverwriteStat(math%yes)
CALL meshfile%OPEN()
CALL mshFile%Export(hdf5=meshfile, group="")
CALL mshFile%DEALLOCATE()
CALL dom%Initiate(meshfile, "")
meshptr => dom%GetMeshPointer()
nelem = meshptr%GetTotalElements()
elemptr => meshptr%GetElemDataPointer(globalElement=1, islocal=math%yes)
CALL Elemdata_Set(obj=elemptr, isActive=math%no)

CALL fedof%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1, dom=dom, ipType=ipopt%Equidistance)
CALL geofedof%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                       order=1, dom=dom, ipType=ipopt%Equidistance)

maxNips = fedof%GetMaxTotalQuadraturePoints()
ALLOCATE (coord(3, maxNips, nelem), weight(maxNips, nelem), &
          val(6, maxNips, nelem), nips(nelem))
CALL fedof%GetQuadraturePointData_(geofedof=geofedof, coord=coord, &
                                   nips=nips, weight=weight)

! Write the cell data and the point cloud
CALL meshptr%GetVtkUnstructuredGridData( &
  points=points, connectivity=connectivity, offsets=offsets, types=types)
CALL vtk%InitiateVTKHDF5(filename=prefix//".vtkhdf", mode=TypeFileOpt%new, &
                         vtkType="UnstructuredGrid", isTransient=math%yes)
CALL vtk%WriteUnstructuredGrid(points, connectivity, offsets, types)
CALL cloud%InitiateVTKHDF5(filename=prefix//"_quad.vtkhdf", &
                           mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid", isTransient=math%yes)
CALL WriteQuadraturePointGrid(file=cloud, coord=coord, nips=nips)

DO step = 1, 2
  DO iel = 1, nelem
    DO ips = 1, maxNips
      val(1:3, ips, iel) = step * coord(:, ips, iel)
      val(4:6, ips, iel) = step * [1.0_DFP, 2.0_DFP, 3.0_DFP]
    END DO
  END DO
  CALL vtk%BeginTimeStep(time=REAL(step, DFP))
  CALL WriteQuadratureCellData(file=vtk, name="average", val=val, &
                               nips=nips, weight=weight)
  CALL WriteQuadratureCellData(file=vtk, name="mean", val=val, nips=nips)
  CALL vtk%EndTimeStep()
  CALL cloud%BeginTimeStep(time=REAL(step, DFP))
  CALL WriteQuadraturePointData(file=cloud, name="stress", val=val, &
                                nips=nips)
  CALL cloud%EndTimeStep()
END DO
CALL vtk%DEALLOCATE()
CALL cloud%DEALLOCATE()

! Centre of each cell of the grid, from its eight vertices
tcells = SIZE(types)
CALL OK(tcells .EQ. nelem - 1, "the grid has no inactive element")
ALLOCATE (centre(3, tcells))
DO icell = 1, tcells
  centre(:, icell) = SUM(points(:, connectivity(offsets(icell) + 1: &
                                                offsets(icell + 1)) + 1), &
                         dim=2) / 8.0_DFP
END DO

! Test 1: the cell data is the value at the centre of its own cell
CALL vtk%InitiateVTKHDF5(filename=prefix//".vtkhdf", &
                         mode=TypeFileOpt%READ, vtkType="UnstructuredGrid")
DO step = 1, 2
  CALL vtk%ReadCellData(name="average", vals=vals, step=step)
  CALL OK(IsCentre(vals, step), "volume average")
  CALL vtk%ReadCellData(name="mean", vals=vals, step=step)
  CALL OK(IsCentre(vals, step), "mean")
END DO
CALL vtk%DEALLOCATE()

! Test 2: the tensor of the point cloud belongs to its point
CALL cloud%InitiateVTKHDF5(filename=prefix//"_quad.vtkhdf", &
                           mode=TypeFileOpt%READ, &
                           vtkType="UnstructuredGrid")
CALL cloud%ReadMesh(points=points, connectivity=connectivity, &
                    offsets=offsets, types=types)
CALL OK(SIZE(points, 2) .EQ. SUM(nips), "number of quadrature points")
CALL cloud%ReadPointData(name="stress", vals=vals, step=2)
isok = ALL(SHAPE(vals) .EQ. [6, SUM(nips)])
IF (isok) isok = ALL(ABS(vals(1:3, :) - 2.0_DFP * points) .LT. tol)
CALL OK(isok, "stress of the point cloud")
CALL cloud%DEALLOCATE()

CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
DEALLOCATE (coord, weight, val, nips, points, connectivity, offsets, &
            types, vals, centre)

CONTAINS

! True if vals is step * [centre, 1, 2, 3] in each cell
FUNCTION IsCentre(vals, step) RESULT(ans)
  REAL(DFP), INTENT(IN) :: vals(:, :)
  INTEGER(I4B), INTENT(IN) :: step
  LOGICAL :: ans
  INTEGER(I4B) :: ii

  ans = ALL(SHAPE(vals) .EQ. [6, tcells])
  IF (.NOT. ans) RETURN
  ans = ALL(ABS(vals(1:3, :) - step * centre) .LT. tol)
  DO ii = 1, 3
    ans = ans .AND. ALL(ABS(vals(3 + ii, :) - step * ii) .LT. tol)
  END DO
END FUNCTION IsCentre

END PROGRAM main
