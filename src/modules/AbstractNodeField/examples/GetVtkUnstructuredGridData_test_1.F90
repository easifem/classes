!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: VTK unstructured grid of the Lagrange cells of a node field
!
! u is an order 3 Lagrange ScalarField_ on square_3x2.h5 (two
! Quadrangle4 cells, [0, 5] x [0, 10] and [5, 10] x [0, 10]), see
! GetVtkUnstructuredGridData_test_1.toml. Each cell has 16 points, and
! the points are not shared between cells, so there are 32 points.
!
!- GetVtkUnstructuredGridData(points, connectivity, offsets, types)
!  allocates the arrays.
!- GetVtkUnstructuredGridData(points, ..., refElemCoord, xij,
!  elemCoord, vtkindx, points_nrow, ...) uses arrays and work arrays
!  given by the caller and returns the used sizes.

PROGRAM main
USE ApproxUtility, ONLY: SoftEq
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "GetVtkUnstructuredGridData_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
INTEGER(I4B), ALLOCATABLE :: connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)
REAL(DFP), ALLOCATABLE :: points(:, :)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

CALL u%GetVtkUnstructuredGridData(points=points, &
                                  connectivity=connectivity, &
                                  offsets=offsets, types=types)

! Test 1: sizes of the allocated arrays
BLOCK
  CALL OK(ALL(SHAPE(points) .EQ. [3, 32]), "shape of points")
  CALL OK(SIZE(connectivity) .EQ. 32, "size of connectivity")
  CALL OK(SIZE(offsets) .EQ. 3, "size of offsets")
  CALL OK(SIZE(types) .EQ. 2, "size of types")
END BLOCK

! Test 2: offsets, types and connectivity
BLOCK
  INTEGER(I4B) :: want(16)

  CALL OK(ALL(offsets .EQ. [0, 16, 32]), "offsets")
  CALL OK(types(1) .EQ. types(2), "same cell type")

  want = [1, 2, 3, 4, 5, 6, 7, 8, 10, 9, 12, 11, 13, 14, 16, 15] - 1
  CALL OK(ALL(connectivity(1:16) .EQ. want), "connectivity of cell 1")
  CALL OK(ALL(connectivity(17:32) .EQ. want + 16), &
          "connectivity of cell 2")
END BLOCK

! Test 3: points of cell 1; cell 2 is cell 1 moved by 5 in x
BLOCK
  REAL(DFP) :: want(3, 16)
  REAL(DFP), PARAMETER :: a = 5.0_DFP / 3.0_DFP
  REAL(DFP), PARAMETER :: b = 10.0_DFP / 3.0_DFP
  REAL(DFP), PARAMETER :: c = 20.0_DFP / 3.0_DFP

  want(1, :) = [0.0_DFP, 5.0_DFP, 5.0_DFP, 0.0_DFP, a, b, 5.0_DFP, &
                5.0_DFP, b, a, 0.0_DFP, 0.0_DFP, a, b, b, a]
  want(2, :) = [0.0_DFP, 0.0_DFP, 10.0_DFP, 10.0_DFP, 0.0_DFP, &
                0.0_DFP, b, c, 10.0_DFP, 10.0_DFP, c, b, b, b, c, c]
  want(3, :) = 0.0_DFP
  CALL OK(ALL(SoftEq(points(:, 1:16), want, tol)), "points of cell 1")

  want(1, :) = want(1, :) + 5.0_DFP
  CALL OK(ALL(SoftEq(points(:, 17:32), want, tol)), "points of cell 2")
END BLOCK

! Test 4: arrays given by the caller, no allocation
BLOCK
  REAL(DFP), ALLOCATABLE :: points2(:, :), refElemCoord(:, :), &
                            xij(:, :), elemCoord(:, :)
  INTEGER(I4B), ALLOCATABLE :: con2(:), offsets2(:), vtkindx(:)
  INTEGER(INT8), ALLOCATABLE :: types2(:)
  INTEGER(I4B) :: maxNNE, maxCon, points_nrow, points_ncol, &
                  con_tsize, offsets_tsize, types_tsize

  maxNNE = geofedof%GetMaxTotalConnectivity()
  maxCon = fedof%GetMaxTotalConnectivity()

  ALLOCATE (points2(3, 32), con2(32), offsets2(3), types2(2))
  ALLOCATE (refElemCoord(3, maxNNE), elemCoord(3, maxNNE))
  ALLOCATE (xij(4, maxCon), vtkindx(maxCon))

  CALL u%GetVtkUnstructuredGridData( &
    points=points2, connectivity=con2, offsets=offsets2, types=types2, &
    refElemCoord=refElemCoord, xij=xij, elemCoord=elemCoord, &
    vtkindx=vtkindx, points_nrow=points_nrow, points_ncol=points_ncol, &
    con_tsize=con_tsize, offsets_tsize=offsets_tsize, &
    types_tsize=types_tsize)

  CALL OK(points_nrow .EQ. 3 .AND. points_ncol .EQ. 32, &
          "no allocation: shape of points")
  CALL OK(con_tsize .EQ. 32, "no allocation: con_tsize")
  CALL OK(offsets_tsize .EQ. 3, "no allocation: offsets_tsize")
  CALL OK(types_tsize .EQ. 2, "no allocation: types_tsize")
  CALL OK(ALL(SoftEq(points2, points, tol)), "no allocation: points")
  CALL OK(ALL(con2 .EQ. connectivity), "no allocation: connectivity")
  CALL OK(ALL(offsets2 .EQ. offsets), "no allocation: offsets")
  CALL OK(ALL(types2 .EQ. types), "no allocation: types")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
IF (ALLOCATED(connectivity)) DEALLOCATE (connectivity)
IF (ALLOCATED(offsets)) DEALLOCATE (offsets)
IF (ALLOCATED(types)) DEALLOCATE (types)
IF (ALLOCATED(points)) DEALLOCATE (points)
END PROGRAM main
