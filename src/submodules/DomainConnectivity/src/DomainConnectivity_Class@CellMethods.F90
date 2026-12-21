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

SUBMODULE(DomainConnectivity_Class) CellMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeMeshOpt
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: Elemdata_meshID
USE IntegerUtility, ONLY: OPERATOR(.IN.)
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: TotalNodesInElement
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "DomainConnectivity_Class@CellMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           CellToCellHelper
!----------------------------------------------------------------------------

! Find the cell of mesh2 with the same topology and the same vertices, for
! each cell of mesh1. Only the vertices are compared, so the order of the
! two cells can be different.

SUBROUTINE CellToCellHelper(obj, mesh1, mesh2, dim2)
  CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
  !! Domain connectivity data, nodeToNode, cellToCell and
  !! cellToCellExtraData are allocated
  CLASS(AbstractMesh_), INTENT(INOUT) :: mesh1, mesh2
  !! meshes of domain1 and domain2
  INTEGER(I4B), INTENT(IN) :: dim2
  !! dimension of mesh2

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "CellToCellHelper()"
#endif
  INTEGER(I4B) :: iel, jj, cell1, cell2, topo1, topo2, tnodes, tvertices, &
    tcells, con1(TypeMeshOpt%maxNNE), con2(TypeMeshOpt%maxNNE)
  INTEGER(I4B), ALLOCATABLE :: cells(:)
  TYPE(ElemData_), POINTER :: elemdata
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  isok = SIZE(obj%nodeToNode) .GE. mesh1%GetMaxNodeNumber()
  CALL AssertError1(isok, myName, &
                    "nodeToNode does not have all nodes of the first mesh")
#endif

  ! GetMaxNodeToElements also initiates the node to elements data
  ALLOCATE (cells(mesh2%GetMaxNodeToElements()))

  cell1loop: DO iel = 1, mesh1%GetTotalElements()

    cell1 = mesh1%GetGlobalElemNumber(iel)
    topo1 = mesh1%GetElemTopology(globalElement=iel, islocal=math%yes)
    tvertices = TotalNodesInElement(topo1)

    ! the vertices are the first nodes of a cell
    CALL mesh1%GetConnectivity_(globalElement=iel, ans=con1, tsize=tnodes, &
                                islocal=math%yes)

    ! con1 has now the nodes of domain2
    con1(1:tvertices) = obj%nodeToNode(con1(1:tvertices))
    isok = ALL(con1(1:tvertices) .GT. 0)
    IF (.NOT. isok) CYCLE cell1loop

    ! tcells is zero if the node is not in mesh2
    CALL mesh2%GetNodeToElements_(ans=cells, tsize=tcells, &
                                  globalNode=con1(1), islocal=math%no)

    cell2loop: DO jj = 1, tcells

      cell2 = cells(jj)
      topo2 = mesh2%GetElemTopology(globalElement=cell2, islocal=math%no)
      IF (topo1 .NE. topo2) CYCLE cell2loop

      CALL mesh2%GetConnectivity_(globalElement=cell2, ans=con2, &
                                  tsize=tnodes, islocal=math%no)

      isok = con2(1:tvertices) .IN. con1(1:tvertices)
      IF (.NOT. isok) CYCLE cell2loop

      elemdata => mesh2%GetElemDataPointer(globalElement=cell2, &
                                           islocal=math%no)
      obj%cellToCell(cell1) = cell2
      obj%cellToCellExtraData(1, cell1) = dim2
      obj%cellToCellExtraData(2, cell1) = Elemdata_meshID(elemdata)
      EXIT cell2loop

    END DO cell2loop

  END DO cell1loop

  NULLIFY (elemdata)
  DEALLOCATE (cells)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE CellToCellHelper

!----------------------------------------------------------------------------
!                                                     InitiateCellToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateCellToCellData1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateCellToCellData1()"
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2
  INTEGER(I4B) :: tsize

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  IF (obj%isCellToCell) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        'cellToCell is already initiated')
  END IF
#endif

  IF (.NOT. obj%isNodeToNode) THEN
    CALL obj%InitiateNodeToNodeData(domain1=domain1, domain2=domain2, &
                                    dim1=dim1, dim2=dim2)
  END IF

  mesh1 => domain1%GetMeshPointer(dim=dim1)
  mesh2 => domain2%GetMeshPointer(dim=dim2)

  tsize = mesh1%GetMaxElemNumber()
  CALL Reallocate(obj%cellToCell, tsize)
  CALL Reallocate(obj%cellToCellExtraData, 2_I4B, tsize)
  obj%isCellToCell = .TRUE.

  CALL CellToCellHelper(obj=obj, mesh1=mesh1, mesh2=mesh2, dim2=dim2)

  NULLIFY (mesh1, mesh2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateCellToCellData1

!----------------------------------------------------------------------------
!                                                     InitiateCellToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateCellToCellData2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateCellToCellData2()"
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2
  INTEGER(I4B) :: tsize, idim
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  IF (obj%isCellToCell) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        'cellToCell is already initiated')
  END IF
#endif

  IF (.NOT. obj%isNodeToNode) THEN
    CALL obj%InitiateNodeToNodeData(domain1=domain1, domain2=domain2)
  END IF

  tsize = domain1%GetMaxElemNumber()
  CALL Reallocate(obj%cellToCell, tsize)
  CALL Reallocate(obj%cellToCellExtraData, 2_I4B, tsize)
  obj%isCellToCell = .TRUE.

  ! points are skipped
  dimloop: DO idim = 1, domain1%GetNSD()

    mesh1 => domain1%GetMeshPointer(dim=idim)
    mesh2 => domain2%GetMeshPointer(dim=idim)

    isok = ASSOCIATED(mesh1) .AND. ASSOCIATED(mesh2)
    IF (.NOT. isok) CYCLE dimloop

    isok = (mesh1%GetTotalElements() .GT. 0) .AND. &
           (mesh2%GetTotalElements() .GT. 0)
    IF (.NOT. isok) CYCLE dimloop

    CALL CellToCellHelper(obj=obj, mesh1=mesh1, mesh2=mesh2, dim2=idim)

  END DO dimloop

  NULLIFY (mesh1, mesh2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateCellToCellData2

!----------------------------------------------------------------------------
!                                                       GetCellToCellPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCellToCellPointer
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetCellToCellPointer()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans => NULL()
  IF (ALLOCATED(obj%cellToCell)) ans => obj%cellToCell

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetCellToCellPointer

!----------------------------------------------------------------------------
!                                                            GetDimEntityNum
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDimEntityNum
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetDimEntityNum()"
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  isok = ALLOCATED(obj%cellToCellExtraData)
  CALL AssertError1(isok, myName, &
                    "No cell to cell data, call InitiateCellToCellData")

  isok = (globalElement .GE. 1) .AND. &
         (globalElement .LE. SIZE(obj%cellToCellExtraData, 2))
  CALL AssertError1(isok, myName, "globalElement is out of bounds")
#endif

  ans = obj%cellToCellExtraData(1:2, globalElement)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetDimEntityNum

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE CellMethods
