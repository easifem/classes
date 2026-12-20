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

SUBMODULE(AbstractMesh_Class) ConstructorMethods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: EqualLine
USE Display_Method, ONLY: ToString
USE ElemData_Class, ONLY: ElemData_Pointer
USE ElemData_Class, ONLY: ElemData_Copy
USE GlobalData, ONLY: stdout
USE Kdtree2_Module, ONLY: Kdtree2_Destroy
USE NodeData_Class, ONLY: NodeData_Pointer
USE NodeData_Class, ONLY: NodeData_Copy
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "AbstractMesh_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
CALL obj%IMPORT(hdf5=hdf5, group=group, DIM=DIM, entities=entities)

obj%readFromFile = .TRUE.
obj%isInitiated = .TRUE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                            Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%readFromFile = .FALSE.
obj%isInitiated = .FALSE.
obj%isNodeToElementsInitiated = .FALSE.
obj%isNodeToNodesInitiated = .FALSE.
obj%isExtraNodeToNodesInitiated = .FALSE.
obj%isElementToElementsInitiated = .FALSE.
obj%isBoundaryDataInitiated = .FALSE.
obj%isFacetDataInitiated = .FALSE.
obj%isEdgeConnectivityInitiated = .FALSE.
obj%isFaceConnectivityInitiated = .FALSE.
obj%uid = 0
obj%tElements_topology_wise = 0
obj%tElemTopologies = 0
obj%elemTopologies = 0
obj%nsd = 0
obj%xidim = 0
obj%maxNNE = 0
obj%maxElemOrder = 0
obj%isMaxElemOrderSet = .FALSE.
obj%maxNptrs = 0
obj%minNptrs = 0
obj%maxElemNum = 0
obj%minElemNum = 0
obj%tNodes = 0
obj%tFaces = 0
obj%tEdges = 0
obj%tElements = 0
obj%minX = 0.0_DFP
obj%maxX = 0.0_DFP
obj%minY = 0.0_DFP
obj%maxY = 0.0_DFP
obj%minZ = 0.0_DFP
obj%maxZ = 0.0_DFP
obj%X = 0.0_DFP
obj%Y = 0.0_DFP
obj%Z = 0.0_DFP
IF (ALLOCATED(obj%boundingEntity)) DEALLOCATE (obj%boundingEntity)
IF (ALLOCATED(obj%local_elemNumber)) DEALLOCATE (obj%local_elemNumber)
IF (ALLOCATED(obj%local_Nptrs)) DEALLOCATE (obj%local_Nptrs)
IF (ALLOCATED(obj%quality)) DEALLOCATE (obj%quality)

IF (ALLOCATED(obj%facetData)) DEALLOCATE (obj%facetData)

! the lists and the trees only point to the node and element data
CALL obj%elementDataList%DEALLOCATE()
CALL obj%elementDataBinaryTree%DEALLOCATE()
CALL obj%nodeDataList%DEALLOCATE()
CALL obj%nodeDataBinaryTree%DEALLOCATE()

! the mesh owns the node and element data
IF (ALLOCATED(obj%nodeData)) THEN
  DO ii = 1, SIZE(obj%nodeData)
    IF (ASSOCIATED(obj%nodeData(ii)%ptr)) DEALLOCATE (obj%nodeData(ii)%ptr)
  END DO
  DEALLOCATE (obj%nodeData)
END IF

IF (ALLOCATED(obj%elementData)) THEN
  DO ii = 1, SIZE(obj%elementData)
    IF (ASSOCIATED(obj%elementData(ii)%ptr)) THEN
      DEALLOCATE (obj%elementData(ii)%ptr)
    END IF
  END DO
  DEALLOCATE (obj%elementData)
END IF

CALL obj%DeallocateKdtree()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    isEmpty
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_isEmpty
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_isEmpty()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = .FALSE.
IF (obj%tElements .LE. 0_I4B) THEN
  ans = .TRUE.
END IF

IF (obj%tNodes .LE. 0_I4B) THEN
  ans = .TRUE.
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_isEmpty

!----------------------------------------------------------------------------
!                                           InitiateDynamicDataStructure
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateDynamicDataStructure
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_InitiateDynamicDataStructure()"
TYPE(CPUTime_) :: TypeCPUTime
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated, myName, "Mesh is not initiated.")
#endif

IF (obj%tElements .EQ. 0) RETURN

CALL obj%elementDataList%Initiate()
CALL obj%elementDataBinaryTree%Initiate()
CALL obj%nodeDataList%Initiate()
CALL obj%nodeDataBinaryTree%Initiate()

#ifdef DEBUG_VER
IF (obj%showTime) THEN
  CALL Display("Showing Time States of InitiateDynamicDataStructure", &
               unitno=stdout)
  CALL EqualLine(unitno=stdout)
  CALL TypeCPUTime%SetStartTime()
END IF
#endif

DO ii = 1, obj%tElements
  CALL obj%elementDataList%Add(obj%elementData(ii)%ptr)
  CALL obj%elementDataBinaryTree%Insert(obj%elementData(ii)%ptr)
END DO

#ifdef DEBUG_VER
IF (obj%showTime) THEN
  CALL TypeCPUTime%SetEndTime()
  CALL Display(modName//" : "//myName// &
               " : time for making elementDataList: "// &
               ToString(TypeCPUTime%GetTime()), unitno=stdout)
END IF
#endif

#ifdef DEBUG_VER
IF (obj%showTime) CALL TypeCPUTime%SetStartTime()
#endif

DO ii = 1, obj%tNodes
  CALL obj%nodeDataList%Add(obj%nodeData(ii)%ptr)
  CALL obj%nodeDataBinaryTree%Insert(obj%nodeData(ii)%ptr)
END DO

#ifdef DEBUG_VER
IF (obj%showTime) THEN
  CALL TypeCPUTime%SetEndTime()
  CALL Display(modName//" : "//myName// &
               " : time for making nodeDataList: "// &
               ToString(TypeCPUTime%GetTime()), unitno=stdout)
  CALL EqualLine(unitno=stdout)
END IF
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_InitiateDynamicDataStructure

!----------------------------------------------------------------------------
!                                             AbstractMeshPointerDeallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE AbstractMeshPointerDeallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "AbstractMeshPointerDeallocate()"
#endif

CLASS(AbstractMesh_), POINTER :: meshptr
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

meshptr => NULL()
IF (ALLOCATED(obj)) THEN
  tsize = SIZE(obj)

  DO ii = 1, tsize

    meshptr => obj(ii)%ptr
    isok = ASSOCIATED(meshptr)
    IF (isok) THEN
      CALL meshptr%DEALLOCATE()
      ! free the mesh object; obj(ii)%ptr must own it
      DEALLOCATE (obj(ii)%ptr)
      meshptr => NULL()
    END IF

  END DO

  DEALLOCATE (obj)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE AbstractMeshPointerDeallocate

!----------------------------------------------------------------------------
!                                                           DeallocateKdtree
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DeallocateKdtree
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_DeallocateKdtree()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (ASSOCIATED(obj%kdtree)) THEN
  ! Kdtree2_Destroy frees only the content of the tree
  CALL Kdtree2_Destroy(obj%kdtree)
  DEALLOCATE (obj%kdtree)
  obj%kdtree => NULL()
END IF

IF (ALLOCATED(obj%kdresult)) DEALLOCATE (obj%kdresult)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_DeallocateKdtree

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
