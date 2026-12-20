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

SUBMODULE(FEDomainConnectivity_Class) NodeMethods
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQ.)
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: OPERATOR(.INTERSECTION.)
USE BoundingBox_Method, ONLY: OPERATOR(.isIntersect.)
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "FEDomainConnectivity_Class@NodeMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           NodeToNodeHelper
!----------------------------------------------------------------------------

! Set nodeToNode(i) = j for each node i of mesh1 and node j of mesh2 that have
! the same coordinates. i and j are global node numbers.

SUBROUTINE NodeToNodeHelper(obj, mesh1, mesh2)
  CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
  !! connectivity object, nodeToNode is allocated
  CLASS(AbstractMesh_), INTENT(INOUT) :: mesh1, mesh2
  !! meshes

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "NodeToNodeHelper()"
#endif
  TYPE(BoundingBox_) :: box, box1, box2
  LOGICAL(LGT) :: isok
  INTEGER(I4B), ALLOCATABLE :: nptrs1(:)
  INTEGER(I4B) :: ii, tnodes1, node1(1), node2(1), nrow, ncol
  REAL(DFP) :: x1(3, 1), x2(3, 1)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  box1 = mesh1%GetBoundingBox()
  box2 = mesh2%GetBoundingBox()

#ifdef DEBUG_VER
  isok = box1.IsIntersect.box2
  CALL AssertError1(isok, myName, &
                    "The two meshes do not overlap")
#endif

  box = box1.INTERSECTION.box2

! INFO: These nptrs are global node number in mesh1
  CALL mesh1%GetNptrsInBox(nptrs=nptrs1, box=box, isStrict=math%no)

  tnodes1 = SIZE(nptrs1)

  x1 = 0.0_DFP
  x2 = 0.0_DFP

  DO ii = 1, tnodes1
    ! INFO: nptrs1 are global node numbers of mesh1
    node1(1) = nptrs1(ii)
    CALL mesh1%GetNodeCoord(globalNode=node1, nodeCoord=x1, &
                            islocal=math%no, nrow=nrow, ncol=ncol)

    !INFO: node2 is global node number in mesh2
    CALL mesh2%GetNearestNode(qv=x1(1:nrow, 1), x=x2(:, 1), &
                              globalNode=node2(1))

    ! only the first nrow components of x1 are set
    isok = ALL(x1(1:nrow, 1) .APPROXEQ. x2(1:nrow, 1))

    IF (isok) obj%nodeToNode(node1(1)) = node2(1)
  END DO

  IF (ALLOCATED(nptrs1)) DEALLOCATE(nptrs1)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE NodeToNodeHelper

!----------------------------------------------------------------------------
!                                                    InitiateNodeToNodeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateNodeToNodeData1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateNodeToNodeData1()"
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2
  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: ii

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL domain1%GetParam(isInitiated=isok)
  CALL AssertError1(isok, myName, &
                    'domain1 is not initiated, first initiate it')
#endif

#ifdef DEBUG_VER
  CALL domain2%GetParam(isInitiated=isok)
  CALL AssertError1(isok, myName, &
                    'domain2 is not initiated, first initiate it')
#endif

  isok = obj%isNodeToNode
  IF (isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName // "::" // myName // " - " // &
                      "It seems, obj%nodeToNode data is already initiated")
#endif

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                            '[END] ')
#endif

    RETURN
  END IF

! nodeToNode is indexed by the global node number of domain1
  ii = domain1%GetMaxNodeNumber()
  CALL Reallocate(obj%nodeToNode, ii)
  obj%isNodeToNode = math%yes

  mesh1 => domain1%GetMeshPointer()
  mesh2 => domain2%GetMeshPointer()
  CALL NodeToNodeHelper(obj=obj, mesh1=mesh1, mesh2=mesh2)
  NULLIFY (mesh1, mesh2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateNodeToNodeData1

!----------------------------------------------------------------------------
!                                                    InitiateNodeToNodeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateNodeToNodeData2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateNodeToNodeData2()"
#endif
  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: ii

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL mesh1%GetParam(isInitiated=isok)
  CALL AssertError1(isok, myName, &
                    'The mesh1 is not initiated, first initiate it')
#endif

#ifdef DEBUG_VER
  CALL mesh2%GetParam(isInitiated=isok)
  CALL AssertError1(isok, myName, &
                    'The mesh2 is not initiated, first initiate it')
#endif

  isok = obj%isNodeToNode
  IF (isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName // "::" // myName // " - " // &
                      "It seems, obj%nodeToNode data is already initiated")
#endif

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                            '[END] ')
#endif

    RETURN
  END IF

! nodeToNode is indexed by the global node number of mesh1
  ii = mesh1%GetMaxNodeNumber()
  CALL Reallocate(obj%nodeToNode, ii)
  obj%isNodeToNode = math%yes

  CALL NodeToNodeHelper(obj=obj, mesh1=mesh1, mesh2=mesh2)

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
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE NodeMethods
