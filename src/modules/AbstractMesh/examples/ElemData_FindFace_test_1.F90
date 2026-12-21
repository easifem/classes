!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find the local face and edge number of an element
!
! Elemdata_FindFace checks if the nodes faceCon form a face of the
! element and returns its local face number. Elemdata_FindEdge does the
! same for an edge. The order of the nodes does not matter. With
! onlyBoundaryElement=.TRUE. both search only boundary elements.
!
! The element is element 35 of the unit cube mesh small_hexa8_mesh.h5,
! a Hexahedron8 with nodes [1,9,10,3,5,11,12,7]. Face [9,10,12,11] is
! its local face 4. Edge [9,10] is its local edge 4.
!
! For an element of order 2, faceCon can have only the vertices of the
! face, or all nodes of the face with the vertices first.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: DOMAIN_BOUNDARY_ELEMENT
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_FindEdge
  USE Elemdata_Class, ONLY: Elemdata_FindFace
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE Elemdata_Class, ONLY: INTERNAL_ELEMENT
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: Hexahedron8
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE GlobalData, ONLY: Tetrahedron10
  USE GlobalData, ONLY: Triangle6
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj, globalElemNum=35_I4B, &
                    elementType=INTERNAL_ELEMENT, &
                    globalNodes=[1, 9, 10, 3, 5, 11, 12, 7], &
                    name=Hexahedron8)

  ! Test 1: find a face, nodes in any order
  BLOCK
    LOGICAL(LGT) :: isFace
    INTEGER(I4B) :: iface
    CALL Elemdata_FindFace(obj=obj, faceCon=[12, 9, 11, 10], &
                           isFace=isFace, localFaceNumber=iface, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(isFace, "FindFace: found")
    CALL OK(iface .EQ. 4_I4B, "FindFace: local face 4")

    CALL Elemdata_FindFace(obj=obj, faceCon=[2, 4, 8, 6], &
                           isFace=isFace, localFaceNumber=iface, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(.NOT. isFace .AND. iface .EQ. 0_I4B, &
            "FindFace: not a face of the element")
  END BLOCK

  ! Test 2: find an edge, nodes in any order
  BLOCK
    LOGICAL(LGT) :: isEdge
    INTEGER(I4B) :: iedge
    CALL Elemdata_FindEdge(obj=obj, edgeCon=[10, 9], isEdge=isEdge, &
                           localEdgeNumber=iedge, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(isEdge, "FindEdge: found")
    CALL OK(iedge .EQ. 4_I4B, "FindEdge: local edge 4")
  END BLOCK

  ! Test 3: an internal element is skipped with onlyBoundaryElement
  BLOCK
    LOGICAL(LGT) :: isFound
    INTEGER(I4B) :: indx
    CALL Elemdata_FindFace(obj=obj, faceCon=[9, 10, 12, 11], &
                           isFace=isFound, localFaceNumber=indx, &
                           onlyBoundaryElement=.TRUE._LGT)
    CALL OK(.NOT. isFound .AND. indx .EQ. 0_I4B, &
            "FindFace: internal element skipped")
    CALL Elemdata_FindEdge(obj=obj, edgeCon=[9, 10], isEdge=isFound, &
                           localEdgeNumber=indx, &
                           onlyBoundaryElement=.TRUE._LGT)
    CALL OK(.NOT. isFound .AND. indx .EQ. 0_I4B, &
            "FindEdge: internal element skipped")
  END BLOCK

  ! Test 4: a domain boundary element is searched with onlyBoundaryElement
  BLOCK
    LOGICAL(LGT) :: isFound
    INTEGER(I4B) :: indx
    CALL Elemdata_Set(obj=obj, elementType=DOMAIN_BOUNDARY_ELEMENT)
    CALL Elemdata_FindFace(obj=obj, faceCon=[9, 10, 12, 11], &
                           isFace=isFound, localFaceNumber=indx, &
                           onlyBoundaryElement=.TRUE._LGT)
    CALL OK(isFound .AND. indx .EQ. 4_I4B, &
            "FindFace: domain boundary element")
    CALL Elemdata_FindEdge(obj=obj, edgeCon=[9, 10], isEdge=isFound, &
                           localEdgeNumber=indx, &
                           onlyBoundaryElement=.TRUE._LGT)
    CALL OK(isFound .AND. indx .EQ. 4_I4B, &
            "FindEdge: domain boundary element")
  END BLOCK

  CALL Elemdata_Deallocate(obj)

  ! Test 5: elements of order 2, with the vertices or all nodes of a face
  BLOCK
    TYPE(Elemdata_) :: tet, tri
    LOGICAL(LGT) :: isFace
    INTEGER(I4B) :: iface

    ! face 4 has the vertices [20,30,40] and the mid-side nodes [2,5,6]
    CALL Elemdata_Set(obj=tet, name=Tetrahedron10, &
                      globalNodes=[10, 20, 30, 40, 1, 2, 3, 4, 5, 6])
    CALL Elemdata_FindFace(obj=tet, faceCon=[40, 20, 30], isFace=isFace, &
                           localFaceNumber=iface, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(isFace .AND. iface .EQ. 4_I4B, "FindFace: vertices, order 2")
    CALL Elemdata_FindFace(obj=tet, faceCon=[20, 30, 40, 2, 5, 6], &
                           isFace=isFace, localFaceNumber=iface, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(isFace .AND. iface .EQ. 4_I4B, "FindFace: all nodes, order 2")

    CALL Elemdata_Set(obj=tri, name=Triangle6, &
                      globalNodes=[10, 20, 30, 1, 2, 3])
    CALL Elemdata_FindFace(obj=tri, faceCon=[10, 30], isFace=isFace, &
                           localFaceNumber=iface, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(isFace .AND. iface .EQ. 3_I4B, "FindFace: side of a triangle")
    CALL Elemdata_FindFace(obj=tri, faceCon=[20, 30, 2], isFace=isFace, &
                           localFaceNumber=iface, &
                           onlyBoundaryElement=.FALSE._LGT)
    CALL OK(isFace .AND. iface .EQ. 2_I4B, &
            "FindFace: all nodes of a side of a triangle")
  END BLOCK
END PROGRAM main
