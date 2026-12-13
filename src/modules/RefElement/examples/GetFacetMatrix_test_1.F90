!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetFacetMatrix method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE RefLine_Class, ONLY: RefLine_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: facets of a line are its two end points
BLOCK
  TYPE(RefLine_) :: obj
  INTEGER(I4B), ALLOCATABLE :: fm(:, :)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  fm = obj%GetFacetMatrix()

  CALL OK(ALL(SHAPE(fm) .EQ. [2, 5]), "line: shape is [2, 5]")
  CALL OK(ALL(fm(1, 1:4) .EQ. [Point1, 0, 1, 1]), &
          "line: first facet is node 1")
  CALL OK(ALL(fm(2, 1:4) .EQ. [Point1, 0, 1, 2]), &
          "line: second facet is node 2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: facets of a triangle are three edges
BLOCK
  TYPE(RefTriangle_) :: obj
  INTEGER(I4B), ALLOCATABLE :: fm(:, :)

  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  fm = obj%GetFacetMatrix()

  CALL OK(ALL(SHAPE(fm) .EQ. [3, 5]), "triangle: shape is [3, 5]")
  CALL OK(ALL(fm(:, 1) .EQ. Line2), "triangle: facets are Line2")
  CALL OK(ALL(fm(:, 2) .EQ. 1), "triangle: facet xidim is 1")
  CALL OK(ALL(fm(:, 3) .EQ. 2), "triangle: a facet has 2 nodes")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
