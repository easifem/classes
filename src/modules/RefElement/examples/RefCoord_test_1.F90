!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing RefCoord method of the reference element classes

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE RefPyramid_Class, ONLY: RefPyramid_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: point gives one point at the origin with 3 rows
BLOCK
  TYPE(RefPoint_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="Lagrange", baseContinuity="H1")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 1]), "point: shape is [3, 1]")
  CALL OK(MAXVAL(ABS(x)) .LT. tol, "point: at the origin")
END BLOCK

! Test 2: line is always the biunit line
BLOCK
  TYPE(RefLine_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="Lagrange", baseContinuity="H1")
  CALL OK(MAXVAL(ABS(x(1, :) - [-1.0_DFP, 1.0_DFP])) .LT. tol, &
          "line: biunit line")
END BLOCK

! Test 3: triangle is unit for Lagrange and biunit for Hierarchy
BLOCK
  TYPE(RefTriangle_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="lagrange", baseContinuity="h1")
  CALL OK(MAXVAL(ABS(x(:, 1))) .LT. tol, &
          "triangle Lagrange: first vertex at origin")

  x = obj%RefCoord(baseInterpolation="Hierarchy", baseContinuity="H1")
  CALL OK(MAXVAL(ABS(x(:, 1) + 1.0_DFP)) .LT. tol, &
          "triangle Hierarchy: first vertex at (-1, -1)")
END BLOCK

! Test 4: quadrangle is biunit for every basis
BLOCK
  TYPE(RefQuadrangle_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="Lagrange", baseContinuity="H1")
  CALL OK(ALL(SHAPE(x) .EQ. [2, 4]), "quadrangle: shape is [2, 4]")
  CALL OK(MAXVAL(ABS(x(:, 1) + 1.0_DFP)) .LT. tol, &
          "quadrangle: first vertex at (-1, -1)")
END BLOCK

! Test 5: tetrahedron is unit for Lagrange
BLOCK
  TYPE(RefTetrahedron_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="Lagrange", baseContinuity="H1")
  CALL OK(MAXVAL(ABS(x(:, 4) - [0.0_DFP, 0.0_DFP, 1.0_DFP])) .LT. tol, &
          "tetrahedron Lagrange: fourth vertex at (0, 0, 1)")
END BLOCK

! Test 6: hexahedron is biunit for every basis
BLOCK
  TYPE(RefHexahedron_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="Lagrange", baseContinuity="H1")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 8]), "hexahedron: shape is [3, 8]")
  CALL OK(MAXVAL(ABS(x(:, 7) - 1.0_DFP)) .LT. tol, &
          "hexahedron: seventh vertex at (1, 1, 1)")
END BLOCK

! Test 7: pyramid is unit for Lagrange and biunit for Orthogonal
BLOCK
  TYPE(RefPyramid_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = obj%RefCoord(baseInterpolation="Lagrange", baseContinuity="H1")
  CALL OK(MAXVAL(ABS(x(:, 5) - [0.5_DFP, 0.5_DFP, 1.0_DFP])) .LT. tol, &
          "pyramid Lagrange: apex at (0.5, 0.5, 1)")

  x = obj%RefCoord(baseInterpolation="Orthogonal", baseContinuity="H1")
  CALL OK(MAXVAL(ABS(x(:, 5) - [0.0_DFP, 0.0_DFP, 1.0_DFP])) .LT. tol, &
          "pyramid Orthogonal: apex at (0, 0, 1)")
END BLOCK

END PROGRAM main
