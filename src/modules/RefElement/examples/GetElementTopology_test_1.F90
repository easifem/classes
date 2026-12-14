!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetElementTopology method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE RefLine_Class, ONLY: RefLine_
USE RefPrism_Class, ONLY: RefPrism_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: line topology is Line
BLOCK
  TYPE(RefLine_) :: obj
  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetElementTopology() .EQ. Line, "line: topology is Line")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: triangle topology is Triangle
BLOCK
  TYPE(RefTriangle_) :: obj
  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetElementTopology() .EQ. Triangle, &
          "triangle: topology is Triangle")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: tetrahedron topology is Tetrahedron
BLOCK
  TYPE(RefTetrahedron_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetElementTopology() .EQ. Tetrahedron, &
          "tetrahedron: topology is Tetrahedron")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: prism topology is Prism
BLOCK
  TYPE(RefPrism_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetElementTopology() .EQ. Prism, "prism: topology is Prism")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
