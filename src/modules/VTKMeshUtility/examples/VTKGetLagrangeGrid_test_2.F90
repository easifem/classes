!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: VTK Lagrange grid of quadrangles of order 1 and 2
!
! The mesh of VTKMeshUtility_test.toml divides the unit square into four
! Quadrangle4 elements. The points are not shared between cells, so a
! grid of order p has 4 (p + 1)**2 points. Order 1 gives VTK_QUAD
! (type 9) cells.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE VTKMeshUtility, ONLY: VTKGetLagrangeGrid
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VTKMeshUtility_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_) :: ufedof, ugeofedof, wfedof, wgeofedof
TYPE(ScalarField_) :: u, w
REAL(DFP), ALLOCATABLE :: points(:, :)
INTEGER(I4B), ALLOCATABLE :: connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=ufedof, geofedof=ugeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%ImportFromToml(fedof=wfedof, geofedof=wgeofedof, dom=dom, &
                      filename=tomlFileName, tomlName="w")

! Test 1: order 1 gives four VTK_QUAD cells with 16 points
BLOCK
  CALL VTKGetLagrangeGrid(fedof=ufedof, geofedof=ugeofedof, &
                          points=points, connectivity=connectivity, &
                          offsets=offsets, types=types)
  CALL OK(ALL(types .EQ. 9_INT8), "order 1: cells are VTK_QUAD")
  CALL OK(SIZE(types) .EQ. 4, "order 1: four cells")
  CALL OK(ALL(SHAPE(points) .EQ. [3, 16]), "order 1: 16 points")
  CALL OK(ALL(offsets .EQ. [0, 4, 8, 12, 16]), "order 1: offsets")
  CALL OK(CellsOwnTheirPoints(), "order 1: no shared points")
END BLOCK

! Test 2: order 2 gives nine points per cell
BLOCK
  CALL VTKGetLagrangeGrid(fedof=wfedof, geofedof=wgeofedof, &
                          points=points, connectivity=connectivity, &
                          offsets=offsets, types=types)
  CALL OK(SIZE(types) .EQ. 4, "order 2: four cells")
  CALL OK(ALL(types .EQ. types(1)), "order 2: one cell type")
  CALL OK(ALL(SHAPE(points) .EQ. [3, 36]), "order 2: 36 points")
  CALL OK(ALL(offsets .EQ. [0, 9, 18, 27, 36]), "order 2: offsets")
  CALL OK(CellsOwnTheirPoints(), "order 2: no shared points")
END BLOCK

! Test 3: points lie in the unit square with z = 0
BLOCK
  CALL OK(ALL(points(1:2, :) .GT. -tol) .AND. &
          ALL(points(1:2, :) .LT. 1.0_DFP + tol), "x, y in [0, 1]")
  CALL OK(ALL(ABS(points(3, :)) .LT. tol), "z is zero")
END BLOCK

CALL u%DEALLOCATE()
CALL w%DEALLOCATE()
CALL ufedof%DEALLOCATE()
CALL ugeofedof%DEALLOCATE()
CALL wfedof%DEALLOCATE()
CALL wgeofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! The point ids of cell i are exactly offsets(i), ..., offsets(i+1)-1
FUNCTION CellsOwnTheirPoints() RESULT(ans)
  LOGICAL :: ans
  INTEGER(I4B) :: icell, ii

  ans = .TRUE.
  DO icell = 1, SIZE(types)
    DO ii = offsets(icell), offsets(icell + 1) - 1
      ans = ans .AND. &
            ANY(connectivity(offsets(icell) + 1:offsets(icell + 1)) &
                .EQ. ii)
    END DO
  END DO
END FUNCTION CellsOwnTheirPoints

END PROGRAM main
