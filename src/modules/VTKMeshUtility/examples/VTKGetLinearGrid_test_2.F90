!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: VTK linear grid of a quadrangle mesh
!
! The mesh very_small_quad4_mesh.h5 divides the unit square into four
! Quadrangle4 elements with nine nodes. Each cell is a VTK_QUAD (type 9)
! with four points. The signed areas of the cells, computed from the
! points and the connectivity, are 0.25 each.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VTKMeshUtility, ONLY: VTKGetLinearGrid
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "VTKMeshUtility_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP), ALLOCATABLE :: points(:, :)
INTEGER(I4B), ALLOCATABLE :: connectivity(:), offsets(:)
INTEGER(INT8), ALLOCATABLE :: types(:)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
mesh => dom%GetMeshPointer()

CALL VTKGetLinearGrid(mesh=mesh, points=points, &
                      connectivity=connectivity, offsets=offsets, &
                      types=types)

! Test 1: sizes of the grid arrays
BLOCK
  CALL OK(ALL(SHAPE(points) .EQ. [3, 9]), "points has shape (3, 9)")
  CALL OK(SIZE(types) .EQ. 4, "four cells")
  CALL OK(SIZE(offsets) .EQ. 5, "nCells + 1 offsets")
  CALL OK(SIZE(connectivity) .EQ. 16, "16 point ids")
END BLOCK

! Test 2: cell types and offsets
BLOCK
  CALL OK(ALL(types .EQ. 9_INT8), "all cells are VTK_QUAD")
  CALL OK(ALL(offsets .EQ. [0, 4, 8, 12, 16]), "offsets step by 4")
END BLOCK

! Test 3: point ids are zero based and each point is used
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL OK(MINVAL(connectivity) .EQ. 0, "smallest point id is 0")
  CALL OK(MAXVAL(connectivity) .EQ. 8, "largest point id is 8")
  isok = .TRUE.
  DO ii = 0, 8
    isok = isok .AND. ANY(connectivity .EQ. ii)
  END DO
  CALL OK(isok, "every point belongs to a cell")
END BLOCK

! Test 4: points lie in the unit square with z = 0
BLOCK
  CALL OK(ALL(points(1:2, :) .GT. -tol) .AND. &
          ALL(points(1:2, :) .LT. 1.0_DFP + tol), "x, y in [0, 1]")
  CALL OK(ALL(ABS(points(3, :)) .LT. tol), "z is zero")
END BLOCK

! Test 5: each cell has area 0.25 with counterclockwise ordering
BLOCK
  INTEGER(I4B) :: icell
  LOGICAL :: isok
  isok = .TRUE.
  DO icell = 1, SIZE(types)
    isok = isok .AND. &
           ABS(CellArea(connectivity(offsets(icell) + 1: &
                                     offsets(icell + 1))) - 0.25_DFP) &
           .LT. tol
  END DO
  CALL OK(isok, "signed area of each cell is 0.25")
END BLOCK

NULLIFY (mesh)
CALL dom%DEALLOCATE()

CONTAINS

! Signed area of a polygon from zero based point ids (shoelace formula)
FUNCTION CellArea(ids) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ids(:)
  REAL(DFP) :: ans
  INTEGER(I4B) :: ii, jj, n

  n = SIZE(ids)
  ans = 0.0_DFP
  DO ii = 1, n
    jj = MOD(ii, n) + 1
    ans = ans + points(1, ids(ii) + 1) * points(2, ids(jj) + 1) &
          - points(1, ids(jj) + 1) * points(2, ids(ii) + 1)
  END DO
  ans = 0.5_DFP * ans
END FUNCTION CellArea

END PROGRAM main
