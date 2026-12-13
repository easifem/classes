!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Triangle3
USE RefLine_Class, ONLY: RefLine_
USE RefTriangle_Class, ONLY: RefTriangle_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(RefLine_) :: line
TYPE(RefTriangle_) :: tri

CALL e%SetQuietMode(math%yes)

! Test 1: line from baseContinuity and baseInterpolation
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  INTEGER(I4B) :: name

  CALL line%Initiate(nsd=1, baseContinuity="H1", &
                     baseInterpolation="LagrangeInterpolation")
  CALL line%GetParam(xij=xij, name=name)

  CALL OK(name .EQ. Line2, "line: name is Line2")
  CALL OK(ALL(SHAPE(xij) .EQ. [1, 2]), "line: shape of xij is [1, 2]")
  CALL OK(MAXVAL(ABS(xij(1, :) - [-1.0_DFP, 1.0_DFP])) .LT. tol, &
          "line: xij is the biunit line")
END BLOCK

! Test 2: line from given nodal coordinates
BLOCK
  REAL(DFP) :: x(1, 2)
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  x(1, :) = [2.0_DFP, 5.0_DFP]
  CALL line%Initiate(nsd=1, xij=x)
  CALL line%GetParam(xij=xij)

  CALL OK(MAXVAL(ABS(xij - x)) .LT. tol, "line: xij is the given xij")
  CALL OK(line%GetNSD() .EQ. 1, "line: nsd is 1")
END BLOCK

! Test 3: triangle with Lagrange basis lives on the unit triangle
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  TYPE(String) :: nameStr, bc, bi

  CALL tri%Initiate(nsd=2, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  CALL tri%GetParam(xij=xij, nameStr=nameStr, baseContinuity=bc, &
                    baseInterpolation=bi)

  CALL OK(tri%GetName() .EQ. Triangle3, "triangle: name is Triangle3")
  CALL OK(MAXVAL(ABS(xij(:, 2) - [1.0_DFP, 0.0_DFP])) .LT. tol, &
          "triangle: second vertex is (1, 0)")
  CALL OK(MAXVAL(ABS(xij(:, 3) - [0.0_DFP, 1.0_DFP])) .LT. tol, &
          "triangle: third vertex is (0, 1)")
  CALL OK(LEN(nameStr%chars()) .GT. 0, "triangle: nameStr is set")
  CALL OK(bc%chars() .EQ. "H1", "triangle: baseContinuity is H1")
  CALL OK(bi%chars() .EQ. "LagrangeInterpolation", &
          "triangle: baseInterpolation is LagrangeInterpolation")
END BLOCK

! Test 4: triangle with Hierarchy basis lives on the biunit triangle
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL tri%Initiate(nsd=2, baseContinuity="H1", &
                    baseInterpolation="HierarchyInterpolation")
  CALL tri%GetParam(xij=xij)

  CALL OK(MAXVAL(ABS(xij(:, 1) - [-1.0_DFP, -1.0_DFP])) .LT. tol, &
          "triangle: first vertex is (-1, -1)")
END BLOCK

CALL line%DEALLOCATE()
CALL tri%DEALLOCATE()
END PROGRAM main
