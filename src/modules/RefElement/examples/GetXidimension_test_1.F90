!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetXidimension method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: point has xidimension 0
BLOCK
  TYPE(RefPoint_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetXidimension() .EQ. 0, "point: xidim is 0")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: line has xidimension 1
BLOCK
  TYPE(RefLine_) :: obj
  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetXidimension() .EQ. 1, "line: xidim is 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: quadrangle has xidimension 2
BLOCK
  TYPE(RefQuadrangle_) :: obj
  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetXidimension() .EQ. 2, "quadrangle: xidim is 2")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: hexahedron has xidimension 3
BLOCK
  TYPE(RefHexahedron_) :: obj
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL OK(obj%GetXidimension() .EQ. 3, "hexahedron: xidim is 3")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
