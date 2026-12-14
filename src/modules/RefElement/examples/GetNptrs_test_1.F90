!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNptrs and GetConnectivity of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE RefHexahedron_Class, ONLY: RefHexahedron_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: quadrangle connectivity
BLOCK
  TYPE(RefQuadrangle_) :: obj
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)

  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  nptrs = obj%GetNptrs()
  CALL OK(ALL(nptrs .EQ. [1, 2, 3, 4]), "quadrangle: nptrs is [1:4]")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: GetConnectivity is the same as GetNptrs
BLOCK
  TYPE(RefHexahedron_) :: obj
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: ii

  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  nptrs = obj%GetConnectivity()
  CALL OK(SIZE(nptrs) .EQ. 8, "hexahedron: 8 nodes")
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 8)]), "hexahedron: nptrs is [1:8]")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
