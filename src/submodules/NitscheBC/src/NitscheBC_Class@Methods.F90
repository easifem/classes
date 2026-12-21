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

SUBMODULE(NitscheBC_Class) Methods
USE AbstractBC_Class, ONLY: AbstractBCDeallocate
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: Elemdata_meshID
USE InputUtility, ONLY: Input
USE ReallocateUtility, ONLY: Reallocate

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "NitscheBC_Class@Methods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractBCDeallocate(obj=obj)

isok = ALLOCATED(obj%cellElem)
IF (isok) DEALLOCATE (obj%cellElem)

isok = ALLOCATED(obj%localFacetID)
IF (isok) DEALLOCATE (obj%localFacetID)

isok = ALLOCATED(obj%cellEntity)
IF (isok) DEALLOCATE (obj%cellEntity)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                       Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Vector()"
#endif
#include "../../include/deallocate_vector.F90"
END PROCEDURE obj_Deallocate_Vector

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Ptr_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Ptr_Vector()"
#endif
#include "../../include/AbstractBC/DeallocateVectorPtr.F90"
END PROCEDURE obj_Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                         GetMinCellEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMinCellEntity
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

ans = 0
tsize = obj%GetMaxCellEntity()
entity_loop: DO ii = 1, tsize
  isok = obj%IsCellEntityPresent(ii)
  IF (.NOT. isok) CYCLE entity_loop
  ans = ii
  EXIT entity_loop
END DO entity_loop
END PROCEDURE obj_GetMinCellEntity

!----------------------------------------------------------------------------
!                                                           GetMaxCellEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxCellEntity
LOGICAL(LGT) :: isok
isok = ALLOCATED(obj%cellEntity)
ans = 0
IF (isok) ans = UBOUND(obj%cellEntity, 1) - 1
END PROCEDURE obj_GetMaxCellEntity

!----------------------------------------------------------------------------
!                                                        IsCellEntityPresent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsCellEntityPresent
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok, abool

isok = ALLOCATED(obj%cellEntity)
ans = .FALSE.

IF (isok) THEN
  tsize = SIZE(obj%cellEntity)
  abool = (entityNum .GE. 1) .AND. (entityNum .LT. tsize)
  IF (abool) THEN
    ii = obj%cellEntity(entityNum + 1) - obj%cellEntity(entityNum)
    ans = ii .GT. 0
  END IF
END IF
END PROCEDURE obj_IsCellEntityPresent

!----------------------------------------------------------------------------
!                                                             GetStartIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetStartIndex
ans = obj%cellEntity(entityNum)
END PROCEDURE obj_GetStartIndex

!----------------------------------------------------------------------------
!                                                                GetEndIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEndIndex
ans = obj%cellEntity(entityNum + 1) - 1
END PROCEDURE obj_GetEndIndex

!----------------------------------------------------------------------------
!                                                               GetCellElem
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCellElem
ans = obj%cellElem(indx)
END PROCEDURE obj_GetCellElem

!----------------------------------------------------------------------------
!                                                            GetLocalFacetID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalFacetID
ans = obj%localFacetID(indx)
END PROCEDURE obj_GetLocalFacetID

!----------------------------------------------------------------------------
!                                                        GetNitscheBCPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNitscheBCPointer
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetNitscheBCPointer"
#endif
#include "../../include/AbstractBC/GetBCPointer.F90"
END PROCEDURE obj_GetNitscheBCPointer

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display_Vector()"
#endif
#include "../../include/display_vector.F90"
END PROCEDURE obj_Display_Vector

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display_Ptr_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display_Ptr_Vector()"
#endif

#include "../../include/display_vector_ptr.F90"
END PROCEDURE obj_Display_Ptr_Vector

!----------------------------------------------------------------------------
!                                                                SetCellData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCellData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCellData()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, jj, tFacet, tEntity, entity, localCell, localFacet
INTEGER(I4B), ALLOCATABLE :: facetEntity(:), nextIndx(:)
CLASS(AbstractDomain_), POINTER :: dom
CLASS(AbstractMesh_), POINTER :: cmesh
TYPE(ElemData_), POINTER :: elemdata

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL obj%GetParam(isSelectionByMeshID=isok)
CALL AssertError1(isok, myName, &
                  "NitscheBC_::obj has isSelectionByMeshID = .FALSE. ")
#endif

isok = ALLOCATED(obj%cellElem)
IF (isok) DEALLOCATE (obj%cellElem)

isok = ALLOCATED(obj%localFacetID)
IF (isok) DEALLOCATE (obj%localFacetID)

isok = ALLOCATED(obj%cellEntity)
IF (isok) DEALLOCATE (obj%cellEntity)

! It does nothing if the face list is ready
CALL obj%SetElemToLocalBoundary()
tFacet = obj%GetTotalElemToFace()

isok = tFacet .GT. 0
IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

dom => obj%GetDomainPointer()
cmesh => dom%GetMeshPointer(dim=dom%GetNSD())

ALLOCATE (facetEntity(tFacet))
DO ii = 1, tFacet
  CALL obj%GetElemToFace(indx=ii, localCellNumber=localCell, &
                         localFaceNumber=localFacet)
  elemdata => cmesh%GetElemDataPointer(globalElement=localCell, &
                                       islocal=math%yes)
  facetEntity(ii) = Elemdata_meshID(elemdata)
END DO

tEntity = MAXVAL(facetEntity)
CALL Reallocate(obj%cellElem, tFacet)
CALL Reallocate(obj%localFacetID, tFacet)
CALL Reallocate(obj%cellEntity, tEntity + 1)

! info: cellEntity(i+1) holds the number of facets of entity i first,
!       then the start index of entity i+1
DO ii = 1, tFacet
  entity = facetEntity(ii)
  obj%cellEntity(entity + 1) = obj%cellEntity(entity + 1) + 1
END DO

obj%cellEntity(1) = 1
DO ii = 1, tEntity
  obj%cellEntity(ii + 1) = obj%cellEntity(ii + 1) + obj%cellEntity(ii)
END DO

! info: put each facet in the next free place of its entity
ALLOCATE (nextIndx(tEntity))
nextIndx = obj%cellEntity(1:tEntity)
DO ii = 1, tFacet
  CALL obj%GetElemToFace(indx=ii, localCellNumber=localCell, &
                         localFaceNumber=localFacet)
  entity = facetEntity(ii)
  jj = nextIndx(entity)
  obj%cellElem(jj) = cmesh%GetGlobalElemNumber(localCell)
  obj%localFacetID(jj) = localFacet
  nextIndx(entity) = jj + 1
END DO

DEALLOCATE (facetEntity, nextIndx)
elemdata => NULL()
cmesh => NULL()
dom => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCellData

!----------------------------------------------------------------------------
!                                                           Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
