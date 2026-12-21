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

SUBMODULE(AbstractBC_Class) GetMethods
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractBC_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
ans = obj%isInit
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                       IsElemToEdgeInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElemToEdgeInitiated
ans = obj%isElemToEdge
END PROCEDURE obj_IsElemToEdgeInitiated

!----------------------------------------------------------------------------
!                                                      IsElemToFaceInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElemToFaceInitiated
ans = obj%isElemToFace
END PROCEDURE obj_IsElemToFaceInitiated

!----------------------------------------------------------------------------
!                                                          GetTotalElemToEdge
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalElemToEdge
ans = obj%tElemToEdge
END PROCEDURE obj_GetTotalElemToEdge

!----------------------------------------------------------------------------
!                                                          GetTotalElemToFace
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalElemToFace
ans = obj%tElemToFace
END PROCEDURE obj_GetTotalElemToFace

!----------------------------------------------------------------------------
!                                                               GetElemToFace
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemToFace
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElemToFace()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = indx .LE. obj%tElemToFace
CALL AssertError1(isok, myName, &
                  "indx ("//ToString(indx)//") > tElemToFace ("// &
                  ToString(obj%tElemToFace)//")")
#endif

localCellNumber = obj%elemToFace(1, indx)
localFaceNumber = obj%elemToFace(2, indx)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElemToFace

!----------------------------------------------------------------------------
!                                                               GetElemToEdge
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemToEdge
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElemToEdge()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = indx .LE. obj%tElemToEdge
CALL AssertError1(isok, myName, &
                  "indx ("//ToString(indx)//") > tElemToEdge ("// &
                  ToString(obj%tElemToEdge)//")")
#endif

localCellNumber = obj%elemToEdge(1, indx)
localEdgeNumber = obj%elemToEdge(2, indx)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElemToEdge

!----------------------------------------------------------------------------
!                                                           GetDomainPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDomainPointer
ans => obj%dom
END PROCEDURE obj_GetDomainPointer

!----------------------------------------------------------------------------
!                                                                 GetMeshID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMeshID
ans = obj%boundary%GetMeshID(dim=dim)
END PROCEDURE obj_GetMeshID

!----------------------------------------------------------------------------
!                                                                 GetMeshID
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMeshID_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetMeshID_()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%boundary%GetMeshID_(dim=dim, ans=ans, tsize=tsize)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetMeshID_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDOFNo
ans = obj%idof
END PROCEDURE obj_GetDOFNo

!----------------------------------------------------------------------------
!                                                           GetTotalNodeNum
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalNodeNum
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalNodeNum()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii, localFaceNumber, localEdgeNumber, localCellNumber, &
                mysize, cellOrder(1), vertex(4), edge(4), tVertices, tEdges
LOGICAL(LGT) :: isBroken
CLASS(AbstractMesh_), POINTER :: mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = ASSOCIATED(obj%dom)
CALL AssertError1(isok, myName, &
                  'AbstractBC_::obj%dom is not associated!')
#endif

ans = 0

CALL obj%SetElemToLocalBoundary()

! In a broken space the mesh vertices, edges and faces own no DOF. A
! boundary face has all DOFs of a line, a triangle or a quadrangle of the
! order of its cell (no DOF if order is zero).
isBroken = fedof%GetIsBrokenSpace()
IF (isBroken) THEN
  mesh => fedof%GetMeshPointer()

  face_loop: DO ii = 1, obj%tElemToFace
    CALL obj%GetElemToFace(indx=ii, localCellNumber=localCellNumber, &
                           localFaceNumber=localFaceNumber)
    CALL fedof%GetCellOrder(ans=cellOrder, tsize=mysize, islocal=math%yes, &
                            globalElement=localCellNumber)
    IF (cellOrder(1) .LT. 1) CYCLE face_loop

    CALL GetFaceTopology(mesh=mesh, localCellNumber=localCellNumber, &
                         localFaceNumber=localFaceNumber, vertex=vertex, &
                         tVertices=tVertices, edge=edge, tEdges=tEdges)

    SELECT CASE (tVertices)
    CASE (3)
      ans = ans + (cellOrder(1) + 1) * (cellOrder(1) + 2) / 2
    CASE (4)
      ans = ans + (cellOrder(1) + 1)**2
    CASE DEFAULT
      ans = ans + cellOrder(1) + 1
    END SELECT
  END DO face_loop

  NULLIFY (mesh)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

mysize = obj%boundary%GetTotalNodeNum(dom=obj%dom)
ans = ans + mysize

DO ii = 1, obj%tElemToFace
  CALL obj%GetElemToFace(indx=ii, localCellNumber=localCellNumber, &
                         localFaceNumber=localFaceNumber)

  mysize = fedof%GetTotalFaceDOF( &
           globalElement=localCellNumber, &
           localFaceNumber=localFaceNumber, islocal=math%yes)
  ans = ans + mysize
END DO

DO ii = 1, obj%tElemToEdge
  CALL obj%GetElemToEdge(indx=ii, localCellNumber=localCellNumber, &
                         localEdgeNumber=localEdgeNumber)

  mysize = fedof%GetTotalEdgeDOF( &
           globalElement=localCellNumber, &
           localEdgeNumber=localEdgeNumber, islocal=math%yes)

  ans = ans + mysize
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalNodeNum

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsUseFunction
ans = obj%isUserFunction
END PROCEDURE obj_IsUseFunction

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetParam
CALL obj%boundary%GetParam(isSelectionByBox=isSelectionByBox, &
                           isSelectionByMeshID=isSelectionByMeshID, &
                           isSelectionByElemNum=isSelectionByElemNum, &
                           isSelectionByNodeNum=isSelectionByNodeNum)

IF (PRESENT(idof)) idof = obj%idof
IF (PRESENT(isTangent)) isTangent = obj%isTangent
IF (PRESENT(isNormal)) isNormal = obj%isNormal
IF (PRESENT(useFunction)) useFunction = obj%isUserFunction
IF (PRESENT(isUserFunction)) isUserFunction = obj%isUserFunction
IF (PRESENT(nodalValueType)) nodalValueType = obj%nodalValueType
IF (PRESENT(isInitiated)) isInitiated = obj%isInit
IF (PRESENT(isUseExternal)) isUseExternal = obj%isUseExternal
IF (PRESENT(isElemToFace)) isElemToFace = obj%isElemToFace
IF (PRESENT(isElemToEdge)) isElemToEdge = obj%isElemToEdge
END PROCEDURE obj_GetParam

!----------------------------------------------------------------------------
!                                                      GetConstantNodalValue
!---------------------------------------------------------------------------

MODULE PROCEDURE obj_GetConstantNodalValue
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetConstantNodalValue()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%nodalValueType .EQ. fevaropt%constant
CALL AssertError1(isok, myName, &
                  "nodalValueType is not constant")
#endif

#ifdef DEBUG_VER
isok = ALLOCATED(obj%nodalValue)
CALL AssertError1(isok, myName, &
                  "nodalValue is not allocated")
#endif

ans = obj%nodalValue(1, 1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetConstantNodalValue

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
