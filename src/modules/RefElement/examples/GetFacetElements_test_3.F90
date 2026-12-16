!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Testing GetFacetElements method of RefPyramid class

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ReferenceTopology_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE RefPyramid_Class, ONLY: RefPyramid_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: a pyramid has 1 quadrangle facet and 4 triangle facets
BLOCK
  TYPE(RefPyramid_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)
  INTEGER(I4B) :: ii, names(5)

  CALL obj%Initiate(nsd=3, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  CALL obj%GetFacetElements(facets)
  CALL OK(SIZE(facets) .EQ. 5, "pyramid: 5 facets")

  DO ii = 1, 5
    names(ii) = facets(ii)%ptr%GetName()
  END DO
  CALL OK(ALL(names .EQ. [Quadrangle4, Triangle3, Triangle3, &
                          Triangle3, Triangle3]), &
          "pyramid: facet 1 is a quadrangle, the others are triangles")

  topo = obj%GetTopology(xidim=2)
  CALL OK(ALL(names .EQ. topo(:)%name), &
          "pyramid: facets are in the order of the face topology")

  CALL OK(facets(1)%ptr%GetNNE() .EQ. 4, "pyramid: facet 1 has 4 nodes")
  CALL OK(facets(5)%ptr%GetNNE() .EQ. 3, "pyramid: facet 5 has 3 nodes")

  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: each facet has the nsd and the basis of the pyramid
BLOCK
  TYPE(RefPyramid_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  TYPE(String) :: bc, bi
  INTEGER(I4B) :: ii
  LOGICAL :: sameNSD, sameContinuity, sameInterpolation

  CALL obj%Initiate(nsd=3, baseContinuity="H1", &
                    baseInterpolation="HierarchyInterpolation")
  CALL obj%GetFacetElements(facets)

  sameNSD = .TRUE.
  sameContinuity = .TRUE.
  sameInterpolation = .TRUE.
  DO ii = 1, SIZE(facets)
    CALL facets(ii)%ptr%GetParam(baseContinuity=bc, baseInterpolation=bi)
    sameNSD = sameNSD .AND. facets(ii)%ptr%GetNSD() .EQ. 3
    sameContinuity = sameContinuity .AND. bc%chars() .EQ. "H1"
    sameInterpolation = sameInterpolation .AND. &
                        bi%chars() .EQ. "HierarchyInterpolation"
  END DO
  CALL OK(sameNSD, "hierarchy pyramid: nsd of the facets is 3")
  CALL OK(sameContinuity, "hierarchy pyramid: baseContinuity is H1")
  CALL OK(sameInterpolation, &
          "hierarchy pyramid: baseInterpolation is HierarchyInterpolation")

  CALL FreeFacets(facets)
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Deallocates the facet elements made by GetFacetElements
SUBROUTINE FreeFacets(facets)
  TYPE(AbstractRefElementPointer_), ALLOCATABLE, INTENT(INOUT) :: facets(:)
  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(facets)
    CALL facets(ii)%ptr%DEALLOCATE()
    DEALLOCATE (facets(ii)%ptr)
  END DO
  DEALLOCATE (facets)
END SUBROUTINE FreeFacets

END PROGRAM main
