!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: GetFacetTopology raises errors in a debug build
!
! An element type without support raises one error.
! An array of facets that is too small raises one error.
! In both cases the facets stay unchanged.
! The program does not stop on errors, so it can count them.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Tetrahedron20
USE GlobalData, ONLY: Triangle21
USE GlobalData, ONLY: Triangle3
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: GetFacetTopology
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: element types without support
BLOCK
  TYPE(Topology_) :: facets(4)

  CALL e%InitCounter()
  CALL GetFacetTopology(elemType=Tetrahedron20, &
                        nptrs=[(ii, ii=1, 20)], ans=facets)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Tetrahedron20: one error")

  CALL e%InitCounter()
  CALL GetFacetTopology(elemType=Triangle21, &
                        nptrs=[(ii, ii=1, 21)], ans=facets)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Triangle21: one error")

  CALL e%InitCounter()
  CALL GetFacetTopology(elemType=Point1, nptrs=[1], ans=facets)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, "Point1: one error")

  CALL OK(ALL(facets(:)%GetNNE() .EQ. 0), "no support: facets unchanged")
END BLOCK

! Test 2: the array of facets is too small
BLOCK
  TYPE(Topology_) :: facets(5)

  CALL e%InitCounter()
  CALL GetFacetTopology(elemType=Triangle3, nptrs=[1, 2, 3], &
                        ans=facets(1:2))
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, &
          "triangle with 2 facets: one error")

  CALL e%InitCounter()
  CALL GetFacetTopology(elemType=Hexahedron8, &
                        nptrs=[(ii, ii=1, 8)], ans=facets)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 1, &
          "hexahedron with 5 facets: one error")

  CALL OK(ALL(facets(:)%GetNNE() .EQ. 0), "too small: facets unchanged")
END BLOCK

! Test 3: a correct call raises no error
BLOCK
  TYPE(Topology_) :: facets(6)

  CALL e%InitCounter()
  CALL GetFacetTopology(elemType=Hexahedron8, &
                        nptrs=[(ii, ii=1, 8)], ans=facets)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. 0, "hexahedron: no error")
  CALL OK(ALL(facets(:)%GetNNE() .EQ. 4), "hexahedron: facets have 4 nodes")
END BLOCK

CALL e%SetStopOnError(math%yes)
CALL e%InitCounter()

END PROGRAM main
