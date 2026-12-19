! This program is a part of EASIFEM library
! Copyright (C) (Since 2020)  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(AbstractMesh_Class) EdgeDataMethods
USE BaseType, ONLY: TypeRefelemOpt
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: INT8
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: RefElemGetGeoParam
USE ReferenceLine_Method, ONLY: MaxOrder_Line
USE SortUtility, ONLY: Sort
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractMesh_Class@EdgeDataMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                  InitiateEdgeConnectivity
!----------------------------------------------------------------------------

! The edges are found with buckets keyed by the smaller global node of the
! edge, as in InitiateFaceConnectivity2D: head(a) is the last edge whose
! smaller node is a, nextEdge links the edges of the same bucket, and
! edgeNode2 is the larger node.
!
! The id of an edge is the order in which it is found first.

MODULE PROCEDURE obj_InitiateEdgeConnectivity
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateEdgeConnectivity()"
#endif

  INTEGER(I4B) :: tElements, iel, elemType, tEdges, &
    localEdges(MaxOrder_Line + 1, TypeRefelemOpt%maxEdges), &
    edge(2), sorted_edge(2), &
    tNodes, iedge, edgeId, totalEdges
  INTEGER(I4B), ALLOCATABLE :: head(:), nextEdge(:), edgeNode2(:)
  !! buckets of edges, see the comment above
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  isok = obj%isEdgeConnectivityInitiated
  IF (isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                            '[END] ')
#endif

    RETURN
  END IF

#ifdef DEBUG_VER
  isok = ALLOCATED(obj%elementData)
  CALL AssertError1(isok, myName, &
                    'AbstractMesh_::obj%elementData not allocated')
#endif

  tElements = obj%GetTotalElements()

  ! every edge of every element is a new edge in the worst case
  CALL Reallocate(head, obj%maxNptrs)
  CALL Reallocate(nextEdge, tElements * TypeRefelemOpt%maxEdges)
  CALL Reallocate(edgeNode2, tElements * TypeRefelemOpt%maxEdges)
  totalEdges = 0

  obj%isEdgeConnectivityInitiated = math%yes

  DO iel = 1, tElements
    isok = .NOT. obj%elementData(iel)%ptr%isActive
    IF (isok) CYCLE

    elemType = obj%elementData(iel)%ptr%name
    CALL RefElemGetGeoParam(elemType=elemType, tEdges=tEdges, tNodes=tNodes, &
                            edgeCon=localEdges, edgeOpt=math%one_i)

    CALL Reallocate(obj%elementData(iel)%ptr%globalEdges, tEdges)
    CALL Reallocate(obj%elementData(iel)%ptr%edgeOrient, tEdges)

    DO iedge = 1, tEdges

      edge = obj%elementData(iel)%ptr%globalNodes(localEdges(1:2, iedge))
      sorted_edge = SORT(edge)

      IF (edge(1) .GT. edge(2)) THEN
        obj%elementData(iel)%ptr%edgeOrient(iedge) = -1_INT8
      ELSE
        obj%elementData(iel)%ptr%edgeOrient(iedge) = 1_INT8
      END IF

      ! search the bucket of the smaller node
      edgeId = head(sorted_edge(1))
      bucketloop: DO
        IF (edgeId .EQ. 0) EXIT bucketloop
        IF (edgeNode2(edgeId) .EQ. sorted_edge(2)) EXIT bucketloop
        edgeId = nextEdge(edgeId)
      END DO bucketloop

      ! new edge
      IF (edgeId .EQ. 0) THEN
        totalEdges = totalEdges + 1
        edgeId = totalEdges
        edgeNode2(edgeId) = sorted_edge(2)
        nextEdge(edgeId) = head(sorted_edge(1))
        head(sorted_edge(1)) = edgeId
      END IF

      obj%elementData(iel)%ptr%globalEdges(iedge) = edgeId

    END DO

  END DO

  obj%tEdges = totalEdges

  DEALLOCATE (head, nextEdge, edgeNode2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif

END PROCEDURE obj_InitiateEdgeConnectivity

!----------------------------------------------------------------------------
!                                                           Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE EdgeDataMethods
