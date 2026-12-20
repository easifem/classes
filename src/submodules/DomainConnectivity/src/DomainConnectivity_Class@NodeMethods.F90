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
USE BoundingBox_Method, ONLY: OPERATOR(.INTERSECTION.)
USE BoundingBox_Method, ONLY: OPERATOR(.isIntersect.)
USE BoundingBox_Method, ONLY: OPERATOR(.Nptrs.)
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

! Set nodeToNode(i) = j for each node i of nptrs1 and node j of nptrs2 that
! have the same coordinates. nptrs1 and nptrs2 are the local node numbers of
! domain1 and domain2, that is, the columns of node1 and node2.

SUBROUTINE MatchNodes(obj, domain1, domain2, node1, node2, nptrs1, nptrs2)
  CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
  !! Domain connectivity data, nodeToNode is allocated
  CLASS(AbstractDomain_), INTENT(IN) :: domain1, domain2
  !! domains
  REAL(DFP), INTENT(IN) :: node1(:, :), node2(:, :)
  !! nodal coordinates of the domains
  INTEGER(I4B), INTENT(IN) :: nptrs1(:), nptrs2(:)
  !! local node numbers to match

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MatchNodes()"
#endif
  INTEGER(I4B) :: ii, jj, nsd, globalNode1
  REAL(DFP) :: x(3)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  nsd = SIZE(node1, 1)

  DO ii = 1, SIZE(nptrs1)
    x(1:nsd) = node1(1:nsd, nptrs1(ii))
    globalNode1 = domain1%GetGlobalNodeNumber(nptrs1(ii))

    matchloop: DO jj = 1, SIZE(nptrs2)
      isok = ALL(x(1:nsd) .APPROXEQ. node2(1:nsd, nptrs2(jj)))
      IF (isok) THEN
        obj%nodeToNode(globalNode1) = domain2%GetGlobalNodeNumber(nptrs2(jj))
        EXIT matchloop
      END IF
    END DO matchloop
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE MatchNodes

!----------------------------------------------------------------------------
!                                                            KeepNodesOfMesh
!----------------------------------------------------------------------------

! Remove the nodes that are not in the mesh from a list of local node numbers
! of the domain.

SUBROUTINE KeepNodesOfMesh(domain, mesh, nptrs)
  CLASS(AbstractDomain_), INTENT(IN) :: domain
  !! domain of the mesh
  CLASS(AbstractMesh_), INTENT(IN) :: mesh
  !! mesh
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: nptrs(:)
  !! local node numbers of the domain

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "KeepNodesOfMesh()"
#endif
  INTEGER(I4B) :: ii
  LOGICAL(LGT), ALLOCATABLE :: mask(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ALLOCATE (mask(SIZE(nptrs)))

  DO ii = 1, SIZE(nptrs)
    mask(ii) = mesh%IsNodePresent( &
               globalNode=domain%GetGlobalNodeNumber(nptrs(ii)), &
               islocal=math%no)
  END DO

  nptrs = PACK(nptrs, mask)
  DEALLOCATE (mask)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE KeepNodesOfMesh

!----------------------------------------------------------------------------
!                                                     InitiateNodeToNodeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateNodeToNodeData1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateNodeToNodeData1()"
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2
  TYPE(BoundingBox_) :: box, box1, box2
  LOGICAL(LGT) :: isok
  INTEGER(I4B), ALLOCATABLE :: nptrs1(:), nptrs2(:)
  REAL(DFP), POINTER :: node1(:, :), node2(:, :)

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

  box = box1.INTERSECTION.box2

  node1 => domain1%GetNodeCoordPointer()
  node2 => domain2%GetNodeCoordPointer()

  ! The box can have nodes of the domain which are not in the mesh
  nptrs1 = box.Nptrs.node1
  nptrs2 = box.Nptrs.node2
  CALL KeepNodesOfMesh(domain=domain1, mesh=mesh1, nptrs=nptrs1)
  CALL KeepNodesOfMesh(domain=domain2, mesh=mesh2, nptrs=nptrs2)

  CALL MatchNodes(obj=obj, domain1=domain1, domain2=domain2, node1=node1, &
                  node2=node2, nptrs1=nptrs1, nptrs2=nptrs2)

  DEALLOCATE (nptrs1, nptrs2)
  NULLIFY (node1, node2, mesh1, mesh2)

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
  TYPE(BoundingBox_) :: box, box1, box2
  LOGICAL(LGT) :: isok
  INTEGER(I4B), ALLOCATABLE :: nptrs1(:), nptrs2(:)
  INTEGER(I4B) :: ii, globalNode
  REAL(DFP), POINTER :: node1(:, :), node2(:, :)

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

  box1 = domain1%GetBoundingBox()
  box2 = domain2%GetBoundingBox()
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

  box = box1.INTERSECTION.box2

  node1 => domain1%GetNodeCoordPointer()
  node2 => domain2%GetNodeCoordPointer()
  nptrs1 = box.Nptrs.node1

  isok = ASSOCIATED(node1, node2)
  IF (isok) THEN
    ! same coordinates: each node maps to itself
    DO ii = 1, SIZE(nptrs1)
      globalNode = domain1%GetGlobalNodeNumber(nptrs1(ii))
      obj%nodeToNode(globalNode) = globalNode
    END DO

  ELSE
    nptrs2 = box.Nptrs.node2
    CALL MatchNodes(obj=obj, domain1=domain1, domain2=domain2, &
                    node1=node1, node2=node2, nptrs1=nptrs1, nptrs2=nptrs2)
    DEALLOCATE (nptrs2)
  END IF

  DEALLOCATE (nptrs1)
  NULLIFY (node1, node2)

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
