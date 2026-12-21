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

SUBMODULE(DomainConnectivity_Class) FacetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeMeshOpt
USE Display_Method, ONLY: ToString
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: Elemdata_meshID
USE ReallocateUtility, ONLY: Reallocate
USE SortUtility, ONLY: QuickSort
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "DomainConnectivity_Class@FacetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            InitiateFacetID
!----------------------------------------------------------------------------

! Allocate facetToCell, one entry for each element of the facet mesh, in
! increasing order of the global element number.

SUBROUTINE InitiateFacetID(obj, facetMesh)
  CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
  !! Domain connectivity data
  CLASS(AbstractMesh_), INTENT(INOUT) :: facetMesh
  !! Mesh of facet elements

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateFacetID()"
#endif
  INTEGER(I4B) :: ii, iface
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ALLOCATE (obj%facetToCell(facetMesh%GetTotalElements()))
  obj%isFacetToCell = .TRUE.

  ii = 0
  facetloop: DO iface = facetMesh%GetMinElemNumber(), &
    facetMesh%GetMaxElemNumber()

    isok = facetMesh%IsElementPresent(globalElement=iface)
    IF (.NOT. isok) CYCLE facetloop

    ii = ii + 1
    obj%facetToCell(ii)%facetID = iface
  END DO facetloop

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE InitiateFacetID

!----------------------------------------------------------------------------
!                                                          FacetToCellHelper
!----------------------------------------------------------------------------

! Find the cells of cellMesh that have a facet on their boundary, for each
! facet of facetToCell. The cells are stored in the columns col1 to col2 of
! GlobalCellData (1 is the master, 2 the slave) in increasing order of their
! global numbers. If col1 equals col2, then only the first cell is stored.
!
! All nodes of a facet must be in the cell mesh, otherwise it has no cell.

SUBROUTINE FacetToCellHelper(obj, facetMesh, cellMesh, dim, col1, col2, &
                             lostFacet)
  CLASS(DomainConnectivity_), INTENT(INOUT) :: obj
  !! Domain connectivity data, facetToCell is allocated
  CLASS(AbstractMesh_), INTENT(INOUT) :: facetMesh
  !! Mesh of facet elements
  CLASS(AbstractMesh_), INTENT(INOUT) :: cellMesh
  !! Mesh of cell elements
  INTEGER(I4B), INTENT(IN) :: dim
  !! dimension of the cells; the entity of a cell is its mesh id
  INTEGER(I4B), INTENT(IN) :: col1, col2
  !! first and last column of GlobalCellData to fill
  INTEGER(I4B), INTENT(OUT) :: lostFacet
  !! first facet that has its nodes in the cell mesh, but no cell.
  !! It is zero if there is no such facet.

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "FacetToCellHelper()"
#endif
  INTEGER(I4B) :: ii, icell, icol, iface, cellNum, localFacetID, tnodes, &
    tcells, nptrs(TypeMeshOpt%maxNNE)
  INTEGER(I4B), ALLOCATABLE :: cells(:)
  TYPE(ElemData_), POINTER :: elemdata
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  lostFacet = 0

  DO ii = 1, SIZE(obj%facetToCell)
    obj%facetToCell(ii)%GlobalCellData(:, col1:col2) = 0
  END DO

  isok = cellMesh%GetTotalElements() .EQ. 0
  IF (isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

  ! GetMaxNodeToElements also initiates the node to elements data
  ALLOCATE (cells(cellMesh%GetMaxNodeToElements()))

  facetloop: DO ii = 1, SIZE(obj%facetToCell)

    iface = obj%facetToCell(ii)%facetID
    CALL facetMesh%GetConnectivity_(globalElement=iface, ans=nptrs, &
                                    tsize=tnodes, islocal=math%no)

    isok = cellMesh%IsAllNodePresent(nptrs(1:tnodes), islocal=math%no)
    IF (.NOT. isok) CYCLE facetloop

    ! a cell with this facet is one of the cells around its first node
    CALL cellMesh%GetNodeToElements_(ans=cells, tsize=tcells, &
                                     globalNode=nptrs(1), islocal=math%no)
    CALL QuickSort(cells, 1_I4B, tcells)

    icol = col1

    cellloop: DO icell = 1, tcells

      cellNum = cells(icell)
      CALL cellMesh%FindFace(globalElement=cellNum, &
                             faceCon=nptrs(1:tnodes), isFace=isok, &
                             localFaceNumber=localFacetID, &
                             onlyBoundaryElement=math%no, islocal=math%no)
      IF (.NOT. isok) CYCLE cellloop

#ifdef DEBUG_VER
      isok = localFacetID .NE. 0
      CALL AssertError1(isok, myName, &
                        "No local facet found for the facet element "// &
                        ToString(iface)//" in the cell "//ToString(cellNum))
#endif

#ifdef DEBUG_VER
      isok = icol .LE. col2
      CALL AssertError1(isok, myName, "The facet element "// &
                        ToString(iface)//" has more than two cells")
#endif

      IF (icol .GT. col2) EXIT cellloop

      elemdata => cellMesh%GetElemDataPointer(globalElement=cellNum, &
                                              islocal=math%no)
      obj%facetToCell(ii)%GlobalCellData(1, icol) = cellNum
      obj%facetToCell(ii)%GlobalCellData(2, icol) = localFacetID
      obj%facetToCell(ii)%GlobalCellData(3, icol) = dim
      obj%facetToCell(ii)%GlobalCellData(4, icol) = Elemdata_meshID(elemdata)
      icol = icol + 1

      IF (col1 .EQ. col2) EXIT cellloop

    END DO cellloop

    isok = (icol .EQ. col1) .AND. (lostFacet .EQ. 0)
    IF (isok) lostFacet = iface

  END DO facetloop

  NULLIFY (elemdata)
  DEALLOCATE (cells)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE FacetToCellHelper

!----------------------------------------------------------------------------
!                                                    InitiateFacetToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetToCellData1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateFacetToCellData1()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: icol, lostFacet

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the other side can be there from an earlier call
  IF (.NOT. obj%isFacetToCell) CALL InitiateFacetID(obj, facetMesh)

#ifdef DEBUG_VER
  isok = SIZE(obj%facetToCell) .EQ. facetMesh%GetTotalElements()
  CALL AssertError1(isok, myName, &
                    "facetToCell belongs to another facetMesh")
#endif

  icol = 2
  IF (isMaster) icol = 1

  CALL FacetToCellHelper(obj=obj, facetMesh=facetMesh, cellMesh=cellMesh, &
                         dim=dim, col1=icol, col2=icol, lostFacet=lostFacet)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateFacetToCellData1

!----------------------------------------------------------------------------
!                                                    InitiateFacetToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetToCellData2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateFacetToCellData2()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: dim, lostFacet
  CLASS(AbstractMesh_), POINTER :: cellMesh

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the data is already there
  IF (obj%isFacetToCell) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  isok = facetMesh%GetXidimension() .LT. masterDomain%GetNSD()
  CALL AssertError1(isok, myName, &
                    "xidimension of facetMesh is not less than the "// &
                    "spatial dimension of masterDomain")
#endif

  CALL InitiateFacetID(obj, facetMesh)

  ! One mesh of dimension dim holds all entities of that dimension
  dim = facetMesh%GetXidimension() + 1

  cellMesh => masterDomain%GetMeshPointer(dim=dim)
  CALL FacetToCellHelper(obj=obj, facetMesh=facetMesh, cellMesh=cellMesh, &
                         dim=dim, col1=1, col2=1, lostFacet=lostFacet)

  cellMesh => slaveDomain%GetMeshPointer(dim=dim)
  CALL FacetToCellHelper(obj=obj, facetMesh=facetMesh, cellMesh=cellMesh, &
                         dim=dim, col1=2, col2=2, lostFacet=lostFacet)

  NULLIFY (cellMesh)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateFacetToCellData2

!----------------------------------------------------------------------------
!                                                    InitiateFacetToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetToCellData3
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateFacetToCellData3()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: lostFacet

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the data is already there
  IF (obj%isFacetToCell) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

  CALL InitiateFacetID(obj, facetMesh)
  CALL FacetToCellHelper(obj=obj, facetMesh=facetMesh, cellMesh=cellMesh, &
                         dim=dim, col1=1, col2=2, lostFacet=lostFacet)

#ifdef DEBUG_VER
  isok = lostFacet .EQ. 0
  CALL AssertError1(isok, myName, "The facet element "// &
                    ToString(lostFacet)//" has no cell")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateFacetToCellData3

!----------------------------------------------------------------------------
!                                                    InitiateFacetToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetToCellData4
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateFacetToCellData4()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: dim, lostFacet
  CLASS(AbstractMesh_), POINTER :: cellMesh

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! the data is already there
  IF (obj%isFacetToCell) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  isok = facetMesh%GetXidimension() .LT. cellDomain%GetNSD()
  CALL AssertError1(isok, myName, &
                    "xidimension of facetMesh is not less than the "// &
                    "spatial dimension of cellDomain")
#endif

  CALL InitiateFacetID(obj, facetMesh)

  ! One mesh of dimension dim holds all entities of that dimension
  dim = facetMesh%GetXidimension() + 1

  cellMesh => cellDomain%GetMeshPointer(dim=dim)
  CALL FacetToCellHelper(obj=obj, facetMesh=facetMesh, cellMesh=cellMesh, &
                         dim=dim, col1=1, col2=2, lostFacet=lostFacet)
  NULLIFY (cellMesh)

#ifdef DEBUG_VER
  IF (lostFacet .NE. 0) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        'The facet element ' // ToString(lostFacet) // &
                        ' has no cell')
  END IF
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateFacetToCellData4

!----------------------------------------------------------------------------
!                                                          MasterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterCellNumber1
  ans = obj%facetToCell(localElement)%GlobalCellData(1, 1)
END PROCEDURE obj_MasterCellNumber1

!----------------------------------------------------------------------------
!                                                           MasterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterCellNumber2
  INTEGER(I4B) :: ii
!
  DO ii = 1, SIZE(localElement)
    ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(1, 1)
  END DO
END PROCEDURE obj_MasterCellNumber2

!----------------------------------------------------------------------------
!                                                           MasterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterCellNumber3
  INTEGER(I4B) :: ii
  IF (ALLOCATED(obj%facetToCell)) THEN
    CALL Reallocate(ans, SIZE(obj%facetToCell))
  ELSE
    ALLOCATE(ans(0))
    RETURN
  END IF
  DO ii = 1, SIZE(ans)
    ans(ii) = obj%facetToCell(ii)%GlobalCellData(1, 1)
  END DO
END PROCEDURE obj_MasterCellNumber3

!----------------------------------------------------------------------------
!                                                            SlaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveCellNumber1
  ans = obj%facetToCell(localElement)%GlobalCellData(1, 2)
END PROCEDURE obj_SlaveCellNumber1

!----------------------------------------------------------------------------
!                                                            SlaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveCellNumber2
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(localElement)
    ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(1, 2)
  END DO
END PROCEDURE obj_SlaveCellNumber2

!----------------------------------------------------------------------------
!                                                            SlaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveCellNumber3
  INTEGER(I4B) :: ii
  IF (ALLOCATED(obj%facetToCell)) THEN
    CALL Reallocate(ans, SIZE(obj%facetToCell))
  ELSE
    ALLOCATE(ans(0))
    RETURN
  END IF
  DO ii = 1, SIZE(ans)
    ans(ii) = obj%facetToCell(ii)%GlobalCellData(1, 2)
  END DO
END PROCEDURE obj_SlaveCellNumber3

!----------------------------------------------------------------------------
!                                                       MasterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterFacetLocalID1
  ans = obj%facetToCell(localElement)%GlobalCellData(2, 1)
END PROCEDURE obj_MasterFacetLocalID1

!----------------------------------------------------------------------------
!                                                       MasterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterFacetLocalID2
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(localElement)
    ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(2, 1)
  END DO
END PROCEDURE obj_MasterFacetLocalID2

!----------------------------------------------------------------------------
!                                                       MasterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterFacetLocalID3
  INTEGER(I4B) :: ii
  IF (ALLOCATED(obj%facetToCell)) THEN
    CALL Reallocate(ans, SIZE(obj%facetToCell))
  ELSE
    ALLOCATE(ans(0))
    RETURN
  END IF
  DO ii = 1, SIZE(ans)
    ans(ii) = obj%facetToCell(ii)%GlobalCellData(2, 1)
  END DO
END PROCEDURE obj_MasterFacetLocalID3

!----------------------------------------------------------------------------
!                                                       SlaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveFacetLocalID1
  ans = obj%facetToCell(localElement)%GlobalCellData(2, 2)
END PROCEDURE obj_SlaveFacetLocalID1

!----------------------------------------------------------------------------
!                                                       SlaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveFacetLocalID2
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(localElement)
    ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(2, 2)
  END DO
END PROCEDURE obj_SlaveFacetLocalID2

!----------------------------------------------------------------------------
!                                                       SlaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveFacetLocalID3
  INTEGER(I4B) :: ii
  IF (ALLOCATED(obj%facetToCell)) THEN
    CALL Reallocate(ans, SIZE(obj%facetToCell))
  ELSE
    ALLOCATE(ans(0))
    RETURN
  END IF
  DO ii = 1, SIZE(ans)
    ans(ii) = obj%facetToCell(ii)%GlobalCellData(2, 2)
  END DO
END PROCEDURE obj_SlaveFacetLocalID3

!----------------------------------------------------------------------------
!                                                               MasterDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterDimTag1
  ans = obj%facetToCell(localElement)%GlobalCellData(3:4, 1)
END PROCEDURE obj_MasterDimTag1

!----------------------------------------------------------------------------
!                                                               MasterDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterDimTag2
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(localElement)
    ans(:, ii) = obj%facetToCell(localElement(ii))%GlobalCellData(3:4, 1)
  END DO
END PROCEDURE obj_MasterDimTag2

!----------------------------------------------------------------------------
!                                                               SlaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterDimTag3
  INTEGER(I4B) :: ii
  IF (isTranspose) THEN
    IF (ALLOCATED(obj%facetToCell)) THEN
      CALL Reallocate(ans, SIZE(obj%facetToCell), 2)
    ELSE
      ALLOCATE(ans(0, 0))
      RETURN
    END IF
    DO ii = 1, SIZE(ans, 1)
      ans(ii, :) = obj%facetToCell(ii)%GlobalCellData(3:4, 1)
    END DO
  ELSE
    IF (ALLOCATED(obj%facetToCell)) THEN
      CALL Reallocate(ans, 2, SIZE(obj%facetToCell))
    ELSE
      ALLOCATE(ans(0, 0))
      RETURN
    END IF
    DO ii = 1, SIZE(ans, 2)
      ans(:, ii) = obj%facetToCell(ii)%GlobalCellData(3:4, 1)
    END DO
  END IF
END PROCEDURE obj_MasterDimTag3

!----------------------------------------------------------------------------
!                                                               SlaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveDimTag1
  ans = obj%facetToCell(localElement)%GlobalCellData(3:4, 2)
END PROCEDURE obj_SlaveDimTag1

!----------------------------------------------------------------------------
!                                                               SlaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveDimTag2
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(localElement)
    ans(:, ii) = obj%facetToCell(localElement(ii))%GlobalCellData(3:4, 2)
  END DO
END PROCEDURE obj_SlaveDimTag2

!----------------------------------------------------------------------------
!                                                               SlaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveDimTag3
  INTEGER(I4B) :: ii
  IF (isTranspose) THEN
    IF (ALLOCATED(obj%facetToCell)) THEN
      CALL Reallocate(ans, SIZE(obj%facetToCell), 2)
    ELSE
      ALLOCATE(ans(0, 0))
      RETURN
    END IF
    DO ii = 1, SIZE(ans, 1)
      ans(ii, :) = obj%facetToCell(ii)%GlobalCellData(3:4, 2)
    END DO
  ELSE
    IF (ALLOCATED(obj%facetToCell)) THEN
      CALL Reallocate(ans, 2, SIZE(obj%facetToCell))
    ELSE
      ALLOCATE(ans(0, 0))
      RETURN
    END IF
    DO ii = 1, SIZE(ans, 2)
      ans(:, ii) = obj%facetToCell(ii)%GlobalCellData(3:4, 2)
    END DO
  END IF
END PROCEDURE obj_SlaveDimTag3

!----------------------------------------------------------------------------
!                                                             GlobalFacetID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GlobalFacetID1
  ans = obj%facetToCell(localElement)%facetID
END PROCEDURE obj_GlobalFacetID1

!----------------------------------------------------------------------------
!                                                             GlobalFacetID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GlobalFacetID2
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(localElement)
    ans(ii) = obj%facetToCell(localElement(ii))%facetID
  END DO
END PROCEDURE obj_GlobalFacetID2

!----------------------------------------------------------------------------
!                                                             GlobalFacetID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GlobalFacetID3
  INTEGER(I4B) :: ii
  IF (ALLOCATED(obj%facetToCell)) THEN
    CALL Reallocate(ans, SIZE(obj%facetToCell))
  ELSE
    ALLOCATE(ans(0))
    RETURN
  END IF
  DO ii = 1, SIZE(ans)
    ans(ii) = obj%facetToCell(ii)%facetID
  END DO
END PROCEDURE obj_GlobalFacetID3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalFacet
  IF (ALLOCATED(obj%facetToCell)) THEN
    ans = SIZE(obj%facetToCell)
  ELSE
    ans = 0
  END IF
END PROCEDURE obj_GetTotalFacet

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE FacetMethods
