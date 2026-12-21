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

SUBMODULE(FEDomainConnectivity_Class) CellMethods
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
  "FEDomainConnectivity_Class@CellMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           CellToCellHelper
!----------------------------------------------------------------------------

! Find the cell of mesh2 with the same topology and the same vertices, for
! each active cell of mesh1. Only the vertices are compared, so the order of
! the two cells can be different.

SUBROUTINE CellToCellHelper(obj, mesh1, mesh2)
  CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
  !! connectivity object to fill, nodeToNode has the nodes of mesh1
  CLASS(AbstractMesh_), INTENT(INOUT) :: mesh1
  !! primary mesh; its local cell numbers index cellToCell
  CLASS(AbstractMesh_), INTENT(INOUT) :: mesh2
  !! secondary mesh; cellToCell holds its global element numbers

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "CellToCellHelper()"
#endif
  INTEGER(I4B) :: iel, jj, cell2, topo1, topo2, tnodes, tvertices, tcells, &
    tsize, dim2, con1(TypeMeshOpt%maxNNE), con2(TypeMeshOpt%maxNNE)
  INTEGER(I4B), ALLOCATABLE :: cells(:)
  TYPE(ElemData_), POINTER :: elemdata
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  tsize = mesh1%GetTotalElements()
  CALL Reallocate(obj%cellToCell, tsize)
  CALL Reallocate(obj%cellToCellExtraData, 2_I4B, tsize)
  obj%isCellToCell = .TRUE.

  dim2 = mesh2%GetXidimension()

  ! GetMaxNodeToElements also initiates the node to elements data
  ALLOCATE (cells(mesh2%GetMaxNodeToElements()))

  cell1loop: DO iel = 1, tsize

    isok = mesh1%IsElementActive(globalElement=iel, islocal=math%yes)
    IF (.NOT. isok) CYCLE cell1loop

    topo1 = mesh1%GetElemTopology(globalElement=iel, islocal=math%yes)
    tvertices = TotalNodesInElement(topo1)

    ! the vertices are the first nodes of a cell
    CALL mesh1%GetConnectivity_(globalElement=iel, ans=con1, tsize=tnodes, &
                                islocal=math%yes)

    ! con1 has now the nodes of mesh2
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
      obj%cellToCell(iel) = cell2
      obj%cellToCellExtraData(1, iel) = dim2
      obj%cellToCellExtraData(2, iel) = Elemdata_meshID(elemdata)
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
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: mesh1, mesh2

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the data is already there
  IF (obj%isCellToCell) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

  ! it keeps the node map if there is one
  CALL obj%InitiateNodeToNodeData(domain1=domain1, domain2=domain2)

#ifdef DEBUG_VER
  ! the object holds the maps of one pair of domains only
  isok = SIZE(obj%nodeToNode) .EQ. domain1%GetMaxNodeNumber()
  CALL AssertError1(isok, myName, &
                    "nodeToNode was made for other domains, call "// &
                    "DEALLOCATE first")
#endif

  mesh1 => domain1%GetMeshPointer()
  mesh2 => domain2%GetMeshPointer()
  CALL CellToCellHelper(obj=obj, mesh1=mesh1, mesh2=mesh2)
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
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the data is already there
  IF (obj%isCellToCell) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

  ! it keeps the node map if there is one
  CALL obj%InitiateNodeToNodeData(mesh1=mesh1, mesh2=mesh2)

#ifdef DEBUG_VER
  ! the object holds the maps of one pair of meshes only
  isok = SIZE(obj%nodeToNode) .EQ. mesh1%GetMaxNodeNumber()
  CALL AssertError1(isok, myName, &
                    "nodeToNode was made for other meshes, call "// &
                    "DEALLOCATE first")
#endif

  CALL CellToCellHelper(obj=obj, mesh1=mesh1, mesh2=mesh2)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateCellToCellData2

!----------------------------------------------------------------------------
!                                                        GetCellToCellPointer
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

  isok = (localElement .GE. 1) .AND. &
         (localElement .LE. SIZE(obj%cellToCellExtraData, 2))
  CALL AssertError1(isok, myName, "localElement is out of bounds")
#endif

  ans = obj%cellToCellExtraData(1:2, localElement)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetDimEntityNum

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE CellMethods
