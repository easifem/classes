! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(OneDimDomain_Class) Methods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "OneDimDomain_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%isInit = math%yes
obj%domain(1:2) = domain(1:2)
obj%totalElements = totalElements
obj%totalNodes = totalElements + 1
obj%isElemLengthUniform = math%yes
CALL Reallocate(obj%elemLength, 1)
obj%elemLength(1) = (domain(2) - domain(1)) / REAL(totalElements, kind=DFP)
CALL obj%SetNodeCoord()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                               ChangeDomain
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ChangeDomain
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ChangeDomain()"
#endif

REAL(DFP) :: scale

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%domain(1:2) = domain(1:2)
IF (obj%isElemLengthUniform) THEN
  obj%elemLength(1) = (domain(2) - domain(1)) &
                      / REAL(obj%totalElements, kind=DFP)
ELSE
  ! keep the ratios of the lengths; the last node is at domain(2)
  scale = (domain(2) - domain(1)) / SUM(obj%elemLength)
  obj%elemLength = scale * obj%elemLength
END IF
CALL obj%SetNodeCoord()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ChangeDomain

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
#endif

REAL(DFP) :: length

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%isInit = math%yes
obj%domain(1:2) = domain(1:2)
obj%isElemLengthUniform = math%yes

! nearest number of elements; the last node is at domain(2)
length = domain(2) - domain(1)
obj%totalElements = MAX(NINT(length / elemLength, kind=I4B), 1_I4B)
CALL Reallocate(obj%elemLength, 1)
obj%elemLength(1) = length / REAL(obj%totalElements, kind=DFP)

obj%totalNodes = obj%totalElements + 1
CALL obj%SetNodeCoord()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate3()"
#endif

INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%isInit = math%yes
obj%domain(1:2) = domain(1:2)
obj%totalElements = totalElements
obj%totalNodes = obj%totalElements + 1

tsize = SIZE(elemLength)

obj%isElemLengthUniform = tsize .EQ. 1

IF (.NOT. obj%isElemLengthUniform) THEN
#ifdef DEBUG_VER
  CALL AssertError3(totalElements, tsize, myName, &
                    "elemLength is too small, a=totalElements, "// &
                    "b=SIZE(elemLength)")
#endif
  tsize = totalElements
END IF

CALL Reallocate(obj%elemLength, tsize)
DO ii = 1, tsize
  obj%elemLength(ii) = elemLength(ii)
END DO

CALL obj%SetNodeCoord()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                               SetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetNodeCoord
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetNodeCoord()"
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Reallocate(obj%nodeCoord, obj%totalNodes)

obj%nodeCoord(1) = obj%domain(1)

IF (obj%isElemLengthUniform) THEN

  DO ii = 2, obj%totalNodes
    obj%nodeCoord(ii) = obj%nodeCoord(ii - 1) + obj%elemLength(1)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

DO ii = 2, obj%totalNodes
  obj%nodeCoord(ii) = obj%nodeCoord(ii - 1) + obj%elemLength(ii - 1)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetNodeCoord

!----------------------------------------------------------------------------
!                                                                 SetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-13
! summary: Set all parameters of the object

MODULE PROCEDURE obj_SetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetParam()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (PRESENT(domain)) CALL obj_SetDomain(obj, domain)
IF (PRESENT(totalElements)) CALL obj_SetTotalElements(obj, totalElements)
IF (PRESENT(totalNodes)) CALL obj_SetTotalNodes(obj, totalNodes)
IF (PRESENT(elemLength)) CALL obj_SetElemLength1(obj, elemLength)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetParam

!----------------------------------------------------------------------------
!                                                                  SetDomain
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetDomain
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetDomain()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%domain = domain

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetDomain

!----------------------------------------------------------------------------
!                                                           SetTotalElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTotalElements
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetTotalElements()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%totalElements = totalElements

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetTotalElements

!----------------------------------------------------------------------------
!                                                              SetTotalNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTotalNodes
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetTotalNodes()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%totalNodes = totalNodes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetTotalNodes

!----------------------------------------------------------------------------
!                                                             SetElemLength1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElemLength1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElemLength1()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = SIZE(VALUE)

#ifdef DEBUG_VER
isok = (tsize .EQ. 1) .OR. (tsize .EQ. obj%totalElements)
CALL AssertError1(isok, myName, &
                  "size of value should be 1 or totalElements, "// &
                  "SIZE(value) = "//ToString(tsize)// &
                  ", totalElements = "//ToString(obj%totalElements))
#endif

CALL Reallocate(obj%elemLength, tsize)

obj%elemLength(1:tsize) = VALUE(1:tsize)
obj%isElemLengthUniform = tsize .EQ. 1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetElemLength1

!----------------------------------------------------------------------------
!                                                             SetElemLength2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElemLength2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElemLength2()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ALLOCATED(obj%elemLength)
CALL AssertError1(isok, myName, &
                  "elemLength array is not allocated")

isok = .NOT. obj%isElemLengthUniform
CALL AssertError1(isok, myName, &
                  "all elements have the same length, "// &
                  "set one length per element first")

isok = (indx .GE. 1) .AND. (indx .LE. SIZE(obj%elemLength))
CALL AssertError1(isok, myName, &
                  "Index out of bounds: indx = "//ToString(indx))
#endif

obj%elemLength(indx) = VALUE

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElemLength2

!----------------------------------------------------------------------------
!                                                                 GetDomain
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDomain
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetDomain()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans(1:2) = obj%domain(1:2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetDomain

!----------------------------------------------------------------------------
!                                                            GetTotalElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalElements
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalElements()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%totalElements

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalElements

!----------------------------------------------------------------------------
!                                                              GetTotalNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalNodes
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalNodes()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%totalNodes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalNodes

!----------------------------------------------------------------------------
!                                                             GetElemLength
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemLength
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElemLength()"
#endif

INTEGER(I4B) :: iel

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isElemLengthUniform) THEN
  ans = obj%elemLength(1)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

iel = obj%GetLocalElemNumber(globalElement=globalElement, islocal=islocal)
ans = obj%elemLength(iel)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElemLength

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: aint

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (PRESENT(msg)) CALL Display(msg, unitno=unitno)
CALL Display(obj%isInit, "isInit: ", unitno=unitno)
IF (.NOT. obj%isInit) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL Display(obj%isElemLengthUniform, "isElemLengthUniform: ", &
             unitno=unitno)
CALL Display(obj%domain, "domain: ", unitno=unitno)
CALL Display(obj%totalElements, "totalElements: ", unitno=unitno)
CALL Display(obj%totalNodes, "totalNodes: ", unitno=unitno)

isok = ALLOCATED(obj%elemLength)
CALL Display(isok, "elemLength is ALLOCATED: ", unitno=unitno)
IF (isok) THEN
  aint = SIZE(obj%elemLength)
  CALL Display(aint, "elemLength SIZE: ", unitno=unitno)
  CALL Display(obj%elemLength, "elemLength: ", unitno=unitno)
END IF

isok = ALLOCATED(obj%nodeCoord)
CALL Display(isok, "nodeCoord is ALLOCATED: ", unitno=unitno)
IF (isok) THEN
  aint = SIZE(obj%nodeCoord)
  CALL Display(aint, "nodeCoord SIZE: ", unitno=unitno)
  CALL Display(obj%nodeCoord, "nodeCoord: ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                            DisplayMeshInfo
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DisplayMeshInfo
! Internal variables
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_DisplayMeshInfo()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: aint

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (PRESENT(msg)) CALL Display(msg, unitno=unitno)
CALL Display(obj%domain, "domain: ", unitno=unitno)
CALL Display(obj%totalNodes, "totalNodes: ", unitno=unitno)
CALL Display(obj%isElemLengthUniform, "isElemLengthUniform: ", &
             unitno=unitno)
CALL Display(obj%totalElements, "totalElements: ", unitno=unitno)

isok = ALLOCATED(obj%elemLength)
IF (isok) THEN
  CALL Display(isok, "elemLength is allocated: ", unitno=unitno)
  aint = SIZE(obj%elemLength)
  CALL Display(aint, "elemLength size: ", unitno=unitno)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_DisplayMeshInfo

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isElemLengthUniform = math%no
obj%domain = math%zero
obj%totalElements = 0
obj%totalNodes = 0
IF (ALLOCATED(obj%elemLength)) DEALLOCATE (obj%elemLength)
IF (ALLOCATED(obj%nodeCoord)) DEALLOCATE (obj%nodeCoord)
obj%isInit = math%no

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                           IsElementPresent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElementPresent
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsElementPresent()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = (globalElement .GE. 1) .AND. &
      (globalElement .LE. obj%totalElements)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_IsElementPresent

!----------------------------------------------------------------------------
!                                                         GetLocalElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalElemNumber
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalElemNumber()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = globalElement

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalElemNumber

!----------------------------------------------------------------------------
!                                                         GetLocalNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalNodeNumber
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetLocalNodeNumber()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = globalNode

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetLocalNodeNumber

!----------------------------------------------------------------------------
!                                                          GetTotalVertexDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalVertexNodes
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalVertexNodes()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%totalNodes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalVertexNodes

!----------------------------------------------------------------------------
!                                                           GetConnectivity_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetConnectivity_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetConnectivity_()"
#endif

INTEGER(I4B) :: iel

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError3(2_I4B, SIZE(ans), myName, &
                  "ans is too small, a=2, b=SIZE(ans)")
#endif

tsize = 2
iel = obj%GetLocalElemNumber(globalElement=globalElement, islocal=islocal)
ans(1) = iel
ans(2) = iel + 1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetConnectivity_

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeCoord
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetNodeCoord()"
#endif

INTEGER(I4B) :: inode

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

inode = obj%GetLocalNodeNumber(globalNode=globalNode, islocal=islocal)
ans = obj%nodeCoord(inode)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetNodeCoord

!----------------------------------------------------------------------------
!                                                        GetElemNumFromCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemNumFromCoord
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElemNumFromCoord()"
#endif

LOGICAL(LGT) :: found
INTEGER(I4B) :: lo, hi, mid

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! not found / out of range
ans = -1

IF ((nodeCoord < obj%nodeCoord(1)) &
    .OR. (nodeCoord > obj%nodeCoord(obj%totalNodes))) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

lo = 1
hi = obj%totalNodes - 1

found = math%no
mainloop: DO WHILE (lo <= hi)
  mid = (lo + hi) / 2
  IF ((nodeCoord >= obj%nodeCoord(mid)) &
      .AND. (nodeCoord <= obj%nodeCoord(mid + 1))) THEN
    ans = mid
    found = math%yes
  ELSE IF (nodeCoord < obj%nodeCoord(mid)) THEN
    hi = mid - 1
  ELSE
    lo = mid + 1
  END IF

  IF (found) THEN
    EXIT mainloop
  END IF
END DO mainloop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElemNumFromCoord

!----------------------------------------------------------------------------
!                                                                     Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
