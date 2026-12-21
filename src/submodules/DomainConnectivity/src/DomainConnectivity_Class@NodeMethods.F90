! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

SUBMODULE(DomainConnectivity_Class) NodeMethods
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQ.)
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: OPERATOR(.isIntersect.)
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "DomainConnectivity_Class@NodeMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 MatchNodes
!----------------------------------------------------------------------------

! Set nodeToNode(i) = j for each node i of mesh1 and node j of mesh2 that have
! the same coordinates. i and j are global node numbers.

SUBROUTINE MatchNodes(obj, mesh1, mesh2)
  CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
  !! Domain connectivity data, nodeToNode is allocated
  CLASS(AbstractMesh_), POINTER, INTENT(IN) :: mesh1, mesh2
  !! meshes

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MatchNodes()"
#endif
  INTEGER(I4B) :: ii, node1, node2, tsize
  REAL(DFP) :: x1(3), x2(3)
  LOGICAL(LGT) :: isok, isSame

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  isSame = ASSOCIATED(mesh1, mesh2)

  DO ii = 1, mesh1%GetTotalNodes()
    node1 = mesh1%GetGlobalNodeNumber(localNode=ii)

    IF (isSame) THEN
      ! each node maps to itself
      obj%nodeToNode(node1) = node1

    ELSE
      CALL mesh1%GetNodeCoord(nodeCoord=x1, tsize=tsize, globalNode=ii, &
                              islocal=math%yes)
      CALL mesh2%GetNearestNode(qv=x1, x=x2, globalNode=node2)
      isok = ALL(x1 .APPROXEQ. x2)
      IF (isok) obj%nodeToNode(node1) = node2
    END IF
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE MatchNodes

!----------------------------------------------------------------------------
!                                                     InitiateNodeToNodeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateNodeToNodeData1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateNodeToNodeData1()"
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2
  TYPE(BoundingBox_) :: box1, box2
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  isok = domain1%IsInitiated()
  CALL AssertError1(isok, myName, "domain1 is not initiated")

  isok = domain2%IsInitiated()
  CALL AssertError1(isok, myName, "domain2 is not initiated")

  IF (obj%isNodeToNode) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        'nodeToNode is already initiated')
  END IF
#endif

  mesh1 => domain1%GetMeshPointer(dim=dim1)
  mesh2 => domain2%GetMeshPointer(dim=dim2)

  CALL Reallocate(obj%nodeToNode, mesh1%GetMaxNodeNumber())
  obj%isNodeToNode = .TRUE.

  box1 = mesh1%GetBoundingBox()
  box2 = mesh2%GetBoundingBox()
  isok = box1.isIntersect.box2

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, "The two meshes do not overlap")
#endif

  ! no overlap: no node matches
  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

  CALL MatchNodes(obj=obj, mesh1=mesh1, mesh2=mesh2)
  NULLIFY (mesh1, mesh2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateNodeToNodeData1

!----------------------------------------------------------------------------
!                                                     InitiateNodeToNodeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateNodeToNodeData2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateNodeToNodeData2()"
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2
  TYPE(BoundingBox_) :: box1, box2
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  isok = domain1%IsInitiated()
  CALL AssertError1(isok, myName, "domain1 is not initiated")

  isok = domain2%IsInitiated()
  CALL AssertError1(isok, myName, "domain2 is not initiated")

  IF (obj%isNodeToNode) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        'nodeToNode is already initiated')
  END IF
#endif

  CALL Reallocate(obj%nodeToNode, domain1%GetMaxNodeNumber())
  obj%isNodeToNode = .TRUE.

  mesh1 => domain1%GetMeshPointer()
  mesh2 => domain2%GetMeshPointer()
  box1 = mesh1%GetBoundingBox()
  box2 = mesh2%GetBoundingBox()
  isok = box1.isIntersect.box2

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, "The two domains do not overlap")
#endif

  ! no overlap: no node matches
  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

  CALL MatchNodes(obj=obj, mesh1=mesh1, mesh2=mesh2)
  NULLIFY (mesh1, mesh2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateNodeToNodeData2

!----------------------------------------------------------------------------
!                                                       GetNodeToNodePointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeToNodePointer
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeToNodePointer()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans => NULL()
  IF (ALLOCATED(obj%nodeToNode)) ans => obj%nodeToNode

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeToNodePointer

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE NodeMethods
