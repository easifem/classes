!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNNE method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE RefPrism_Class, ONLY: RefPrism_
USE RefPyramid_Class, ONLY: RefPyramid_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: point has 1 node
BLOCK
  TYPE(RefPoint_) :: obj
  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 1, "point: nne is 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: line has 2 nodes
BLOCK
  TYPE(RefLine_) :: obj
  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 2, "line: nne is 2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: triangle has 3 nodes
BLOCK
  TYPE(RefTriangle_) :: obj
  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 3, "triangle: nne is 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: quadrangle has 4 nodes
BLOCK
  TYPE(RefQuadrangle_) :: obj
  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 4, "quadrangle: nne is 4")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: tetrahedron has 4 nodes
BLOCK
  TYPE(RefTetrahedron_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 4, "tetrahedron: nne is 4")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 6: hexahedron has 8 nodes
BLOCK
  TYPE(RefHexahedron_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 8, "hexahedron: nne is 8")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 7: prism has 6 nodes
BLOCK
  TYPE(RefPrism_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 6, "prism: nne is 6")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 8: pyramid has 5 nodes
BLOCK
  TYPE(RefPyramid_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetNNE() .EQ. 5, "pyramid: nne is 5")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
