!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the neighbours of an element
!
! globalElements of an element holds one triple per neighbour: the
! global number of the neighbour, the local facet of this element and
! the local facet of the neighbour. boundaryData holds the local facets
! of this element that lie on the domain boundary.
!
! Elemdata_GetElementToElements has two forms. The first returns only
! the neighbour numbers. The second returns the triples as rows of a
! matrix; with includeBoundaryElement=.TRUE. it adds one row per
! boundary facet: (this element, local facet, 0).
!
! The element is element 13 of a 2 x 2 mesh of Quadrangle4 elements.
! Its neighbours are 15 (facet 2 of 13, facet 4 of 15) and 14 (facet 3
! of 13, facet 1 of 14). Its facets 1 and 4 lie on the boundary.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: DOMAIN_BOUNDARY_ELEMENT
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_GetBoundaryData
  USE Elemdata_Class, ONLY: Elemdata_GetElementToElements
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalElements
  USE Elemdata_Class, ONLY: Elemdata_GetTotalBoundaryData
  USE Elemdata_Class, ONLY: Elemdata_GetTotalGlobalElements
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE GlobalData, ONLY: Quadrangle4
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj, globalElemNum=13_I4B, &
                    elementType=DOMAIN_BOUNDARY_ELEMENT, &
                    globalNodes=[1, 5, 9, 7], name=Quadrangle4, &
                    globalElements=[15, 2, 4, 14, 3, 1], &
                    boundaryData=[1, 4])

  ! Test 1: raw lists and their sizes
  BLOCK
    INTEGER(I4B) :: buf(8), tsize
    CALL OK(Elemdata_GetTotalGlobalElements(obj) .EQ. 6_I4B, &
            "GetTotalGlobalElements")
    CALL Elemdata_GetGlobalElements(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [15, 2, 4, 14, 3, 1]), &
            "GetGlobalElements")
    CALL OK(Elemdata_GetTotalBoundaryData(obj) .EQ. 2_I4B, &
            "GetTotalBoundaryData")
    CALL Elemdata_GetBoundaryData(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [1, 4]), "GetBoundaryData")
  END BLOCK

  ! Test 2: neighbour numbers only
  BLOCK
    INTEGER(I4B) :: ans(4), tsize
    CALL Elemdata_GetElementToElements(obj=obj, ans=ans, tsize=tsize)
    CALL OK(tsize .EQ. 2_I4B, "GetElementToElements1: size")
    CALL OK(ALL(ans(1:2) .EQ. [15, 14]), "GetElementToElements1: values")
  END BLOCK

  ! Test 3: neighbour triples as rows
  BLOCK
    INTEGER(I4B) :: ans(8, 3), nrow, ncol
    CALL Elemdata_GetElementToElements(obj=obj, ans=ans, nrow=nrow, &
                                       ncol=ncol)
    CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 3_I4B, &
            "GetElementToElements2: shape")
    CALL OK(ALL(ans(1, :) .EQ. [15, 2, 4]), &
            "GetElementToElements2: row 1")
    CALL OK(ALL(ans(2, :) .EQ. [14, 3, 1]), &
            "GetElementToElements2: row 2")
  END BLOCK

  ! Test 4: add the boundary facets as rows
  BLOCK
    INTEGER(I4B) :: ans(8, 3), nrow, ncol
    CALL Elemdata_GetElementToElements(obj=obj, ans=ans, nrow=nrow, &
                                       ncol=ncol, &
                                       includeBoundaryElement=.TRUE._LGT)
    CALL OK(nrow .EQ. 4_I4B, "includeBoundaryElement: nrow")
    CALL OK(ALL(ans(3, :) .EQ. [13, 1, 0]), &
            "includeBoundaryElement: row 3")
    CALL OK(ALL(ans(4, :) .EQ. [13, 4, 0]), &
            "includeBoundaryElement: row 4")
  END BLOCK

  CALL Elemdata_Deallocate(obj)
END PROGRAM main
