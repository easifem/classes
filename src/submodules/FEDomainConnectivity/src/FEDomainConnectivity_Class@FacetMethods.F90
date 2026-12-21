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

SUBMODULE(FEDomainConnectivity_Class) FacetMethods
USE DomainConnectivity_Class, ONLY: DomainConnectivity_
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "FEDomainConnectivity_Class@FacetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            CopyFacetToCell
!----------------------------------------------------------------------------

! Copy the facet to cell data of a DomainConnectivity_ object, which finds
! the cells of the facets.

SUBROUTINE CopyFacetToCell(obj, source, isMaster, isSlave)
  CLASS(FEDomainConnectivity_), INTENT(INOUT) :: obj
  !! connectivity object to fill
  TYPE(DomainConnectivity_), INTENT(IN) :: source
  !! object with the facet to cell data
  LOGICAL(LGT), INTENT(IN) :: isMaster, isSlave
  !! if true, the master (slave) cells are copied

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "CopyFacetToCell()"
  LOGICAL(LGT) :: isok
#endif
  INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  tsize = source%GetTotalFacet()

  IF (.NOT. obj%isFacetToCell) THEN
    ALLOCATE (obj%facetToCell(tsize))
    obj%isFacetToCell = .TRUE.
  END IF

#ifdef DEBUG_VER
  isok = SIZE(obj%facetToCell) .EQ. tsize
  CALL AssertError1(isok, myName, &
                    "facetToCell belongs to another facet mesh")
#endif

  DO ii = 1, tsize
    obj%facetToCell(ii)%facetID = source%GlobalFacetID(ii)

    IF (isMaster) THEN
      obj%facetToCell(ii)%GlobalCellData(1, 1) = source%MasterCellNumber(ii)
      obj%facetToCell(ii)%GlobalCellData(2, 1) = source%MasterFacetLocalID(ii)
      obj%facetToCell(ii)%GlobalCellData(3:4, 1) = source%MasterDimTag(ii)
    END IF

    IF (isSlave) THEN
      obj%facetToCell(ii)%GlobalCellData(1, 2) = source%SlaveCellNumber(ii)
      obj%facetToCell(ii)%GlobalCellData(2, 2) = source%SlaveFacetLocalID(ii)
      obj%facetToCell(ii)%GlobalCellData(3:4, 2) = source%SlaveDimTag(ii)
    END IF
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE CopyFacetToCell

!----------------------------------------------------------------------------
!                                                    InitiateFacetToCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetToCellData1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_InitiateFacetToCellData1()"
#endif
  TYPE(DomainConnectivity_) :: source

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL source%InitiateFacetToCellData(facetMesh=facetFEMesh, &
                                      cellMesh=cellFEMesh, dim=dim, &
                                      isMaster=isMaster)
  CALL CopyFacetToCell(obj=obj, source=source, isMaster=isMaster, &
                       isSlave=.NOT. isMaster)
  CALL source%DEALLOCATE()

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
#endif
  TYPE(DomainConnectivity_) :: source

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

  CALL source%InitiateFacetToCellData(facetMesh=facetFEMesh, &
                                      masterDomain=masterFEDomain, &
                                      slaveDomain=slaveFEDomain)
  CALL CopyFacetToCell(obj=obj, source=source, isMaster=.TRUE., &
                       isSlave=.TRUE.)
  CALL source%DEALLOCATE()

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
#endif
  TYPE(DomainConnectivity_) :: source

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

  CALL source%InitiateFacetToCellData(facetMesh=facetFEMesh, &
                                      cellMesh=cellFEMesh, dim=dim)
  CALL CopyFacetToCell(obj=obj, source=source, isMaster=.TRUE., &
                       isSlave=.TRUE.)
  CALL source%DEALLOCATE()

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
#endif
  TYPE(DomainConnectivity_) :: source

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

  CALL source%InitiateFacetToCellData(facetMesh=facetFEMesh, &
                                      cellDomain=cellFEDomain)
  CALL CopyFacetToCell(obj=obj, source=source, isMaster=.TRUE., &
                       isSlave=.TRUE.)
  CALL source%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_InitiateFacetToCellData4

!----------------------------------------------------------------------------
!                                                          masterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterCellNumber1
ans = obj%facetToCell(localElement)%GlobalCellData(1, 1)
END PROCEDURE obj_MasterCellNumber1

!----------------------------------------------------------------------------
!                                                           masterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterCellNumber2
INTEGER(I4B) :: ii, tsize
tsize = SIZE(localElement)
DO ii = 1, tsize
  ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(1, 1)
END DO
END PROCEDURE obj_MasterCellNumber2

!----------------------------------------------------------------------------
!                                                           masterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterCellNumber3
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: isok

isok = ALLOCATED(obj%facetToCell)
IF (isok) THEN
  tsize = SIZE(obj%facetToCell)
ELSE
  tsize = 0
END IF

CALL Reallocate(ans, tsize)

CALL obj%GetMasterCellNumber(VALUE=ans)
END PROCEDURE obj_MasterCellNumber3

!----------------------------------------------------------------------------
!                                                           masterCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMasterCellNumber
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

tsize = 0
isok = ALLOCATED(obj%facetToCell)
IF (isok) THEN
  tsize = SIZE(obj%facetToCell)
END IF

DO ii = 1, tsize
  VALUE(ii) = obj%facetToCell(ii)%GlobalCellData(1, 1)
END DO
END PROCEDURE obj_GetMasterCellNumber

!----------------------------------------------------------------------------
!                                                            slaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveCellNumber1
ans = obj%facetToCell(localElement)%GlobalCellData(1, 2)
END PROCEDURE obj_SlaveCellNumber1

!----------------------------------------------------------------------------
!                                                            slaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveCellNumber2
INTEGER(I4B) :: ii, tsize
tsize = SIZE(localElement)
DO ii = 1, tsize
  ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(1, 2)
END DO
END PROCEDURE obj_SlaveCellNumber2

!----------------------------------------------------------------------------
!                                                            slaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveCellNumber3
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: isok

tsize = 0
isok = ALLOCATED(obj%facetToCell)
IF (isok) THEN
  tsize = SIZE(obj%facetToCell)
ELSE
  tsize = 0
END IF

CALL Reallocate(ans, tsize)
CALL obj%GetSlaveCellNumber(ans)
END PROCEDURE obj_SlaveCellNumber3

!----------------------------------------------------------------------------
!                                                          GetSlaveCellNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSlaveCellNumber
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

tsize = 0
isok = ALLOCATED(obj%facetToCell)
IF (isok) THEN
  tsize = SIZE(obj%facetToCell)
END IF

DO ii = 1, tsize
  VALUE(ii) = obj%facetToCell(ii)%GlobalCellData(1, 2)
END DO
END PROCEDURE obj_GetSlaveCellNumber

!----------------------------------------------------------------------------
!                                                         MasterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterFacetLocalID1
ans = obj%facetToCell(localElement)%GlobalCellData(2, 1)
END PROCEDURE obj_MasterFacetLocalID1

!----------------------------------------------------------------------------
!                                                       masterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterFacetLocalID2
INTEGER(I4B) :: ii, tsize

tsize = SIZE(localElement)
DO ii = 1, tsize
  ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(2, 1)
END DO
END PROCEDURE obj_MasterFacetLocalID2

!----------------------------------------------------------------------------
!                                                       masterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterFacetLocalID3
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: isok

tsize = 0
isok = ALLOCATED(obj%facetToCell)
IF (isok) THEN
  tsize = SIZE(obj%facetToCell)
END IF

CALL Reallocate(ans, tsize)
CALL obj%GetMasterFacetLocalID(ans)
END PROCEDURE obj_MasterFacetLocalID3

!----------------------------------------------------------------------------
!                                                      GetMasterFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMasterFacetLocalID
INTEGER(I4B) :: ii, tsize

tsize = obj%GetTotalFacet()

DO ii = 1, tsize
  VALUE(ii) = obj%facetToCell(ii)%GlobalCellData(2, 1)
END DO
END PROCEDURE obj_GetMasterFacetLocalID

!----------------------------------------------------------------------------
!                                                          SlaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveFacetLocalID1
ans = obj%facetToCell(localElement)%GlobalCellData(2, 2)
END PROCEDURE obj_SlaveFacetLocalID1

!----------------------------------------------------------------------------
!                                                          SlaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveFacetLocalID2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(localElement)
  ans(ii) = obj%facetToCell(localElement(ii))%GlobalCellData(2, 2)
END DO
END PROCEDURE obj_SlaveFacetLocalID2

!----------------------------------------------------------------------------
!                                                       slaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveFacetLocalID3
INTEGER(I4B) :: tsize

tsize = obj%GetTotalFacet()

CALL Reallocate(ans, tsize)
CALL obj%GetSlaveFacetLocalID(VALUE=ans)

END PROCEDURE obj_SlaveFacetLocalID3

!----------------------------------------------------------------------------
!                                                       GetSlaveFacetLocalID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSlaveFacetLocalID
INTEGER(I4B) :: ii, tsize

tsize = obj%GetTotalFacet()

DO ii = 1, tsize
  VALUE(ii) = obj%facetToCell(ii)%GlobalCellData(2, 2)
END DO
END PROCEDURE obj_GetSlaveFacetLocalID

!----------------------------------------------------------------------------
!                                                               masterDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterDimTag1
ans = obj%facetToCell(localElement)%GlobalCellData(3:4, 1)
END PROCEDURE obj_MasterDimTag1

!----------------------------------------------------------------------------
!                                                               masterDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterDimTag2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(localElement)
  ans(:, ii) = obj%facetToCell(localElement(ii))%GlobalCellData(3:4, 1)
END DO
END PROCEDURE obj_MasterDimTag2

!----------------------------------------------------------------------------
!                                                               slaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MasterDimTag3
INTEGER(I4B) :: tsize

tsize = obj%GetTotalFacet()

IF (isTranspose) THEN
  CALL Reallocate(ans, tsize, 2_I4B)
ELSE
  CALL Reallocate(ans, 2_I4B, tsize)
END IF

CALL obj%GetMasterDimTag(isTranspose=isTranspose, VALUE=ans)
END PROCEDURE obj_MasterDimTag3

!----------------------------------------------------------------------------
!                                                            GetMasterDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMasterDimTag
INTEGER(I4B) :: ii, tsize

tsize = obj%GetTotalFacet()

IF (isTranspose) THEN

  DO ii = 1, tsize
    VALUE(ii, 1) = obj%facetToCell(ii)%GlobalCellData(3, 1)
  END DO

  DO ii = 1, tsize
    VALUE(ii, 2) = obj%facetToCell(ii)%GlobalCellData(4, 1)
  END DO

  RETURN

END IF

DO ii = 1, tsize
  VALUE(1:2, ii) = obj%facetToCell(ii)%GlobalCellData(3:4, 1)
END DO

END PROCEDURE obj_GetMasterDimTag

!----------------------------------------------------------------------------
!                                                               slaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveDimTag1
ans = obj%facetToCell(localElement)%GlobalCellData(3:4, 2)
END PROCEDURE obj_SlaveDimTag1

!----------------------------------------------------------------------------
!                                                               slaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveDimTag2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(localElement)
  ans(1:2, ii) = obj%facetToCell(localElement(ii))%GlobalCellData(3:4, 2)
END DO
END PROCEDURE obj_SlaveDimTag2

!----------------------------------------------------------------------------
!                                                               slaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SlaveDimTag3
INTEGER(I4B) :: tsize

tsize = obj%GetTotalFacet()

IF (isTranspose) THEN
  CALL Reallocate(ans, tsize, 2_I4B)
ELSE
  CALL Reallocate(ans, 2_I4B, tsize)
END IF

CALL obj%GetSlaveDimTag(isTranspose=isTranspose, VALUE=ans)
END PROCEDURE obj_SlaveDimTag3

!----------------------------------------------------------------------------
!                                                             GetSlaveDimTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSlaveDimTag
INTEGER(I4B) :: ii, tsize

tsize = obj%GetTotalFacet()

IF (isTranspose) THEN

  DO ii = 1, tsize
    VALUE(ii, 1) = obj%facetToCell(ii)%GlobalCellData(3, 2)
    VALUE(ii, 2) = obj%facetToCell(ii)%GlobalCellData(4, 2)
  END DO

ELSE

  DO ii = 1, tsize
    VALUE(1:2, ii) = obj%facetToCell(ii)%GlobalCellData(3:4, 2)
  END DO

END IF

END PROCEDURE obj_GetSlaveDimTag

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
INTEGER(I4B) :: tsize

tsize = obj%GetTotalFacet()
CALL Reallocate(ans, tsize)

CALL obj%GetGlobalFacetID(ans)

END PROCEDURE obj_GlobalFacetID3

!----------------------------------------------------------------------------
!                                                          GetGlobalFacetID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalFacetID
INTEGER(I4B) :: ii, tsize

tsize = obj%GetTotalFacet()

DO ii = 1, tsize
  VALUE(ii) = obj%facetToCell(ii)%facetID
END DO
END PROCEDURE obj_GetGlobalFacetID

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalFacet
ans = 0
IF (ALLOCATED(obj%facetToCell)) THEN
  ans = SIZE(obj%facetToCell)
END IF
END PROCEDURE obj_GetTotalFacet

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE FacetMethods
