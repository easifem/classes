! This program is a part of EASIFEM library
!) Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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

SUBMODULE(FEDOF_Class) GetMethods
USE BaseType, ONLY: ReferenceElementInfo => TypeRefelemOpt
USE BaseType, ONLY: TypeMeshOpt
USE Display_Method, ONLY: ToString
USE Display_Method, ONLY: Display
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: ElemData_GetTotalEntities
USE ElemData_Class, ONLY: ElemData_GetTotalGlobalVertexNodes
USE ElemData_Class, ONLY: ElemData_GetEdge
USE ElemData_Class, ONLY: ElemData_GetFace
USE ElemData_Class, ONLY: ElemData_GetCell
USE ReferenceElement_Method, ONLY: IsQuadrangle
USE ReferenceElement_Method, ONLY: RefElemGetGeoParam
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "FEDOF_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            GetTotalCells
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalCells
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalCells()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%tCells

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalCells

!----------------------------------------------------------------------------
!                                                               GetCaseName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCaseName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCaseName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%baseContinuity//obj%baseInterpolation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetCaseName

!----------------------------------------------------------------------------
!                                                               GetVertexDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetVertexDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetVertexDOF()'
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isBrokenSpace) THEN
  tsize = 0
ELSE
  tsize = 1
  ans(1) = obj%mesh%GetLocalNodeNumber(globalNode=globalNode, islocal=islocal)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetVertexDOF

!----------------------------------------------------------------------------
!                                                                 GetEdgeDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEdgeDOF1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetEdgeDOF1()"
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = 0
DO ii = obj%edgeIA(globalEdge), obj%edgeIA(globalEdge + 1) - 1
  tsize = tsize + 1
  ans(tsize) = ii
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetEdgeDOF1

!----------------------------------------------------------------------------
!                                                           GetTotalEdgeDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalEdgeDOF1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalEdgeDOF1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%edgeIA(globalEdge + 1) - obj%edgeIA(globalEdge)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalEdgeDOF1

!----------------------------------------------------------------------------
!                                                                 GetEdgeDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEdgeDOF2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetEdgeDOF2()"
#endif
INTEGER(I4B) :: globalEdge

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

globalEdge = obj%mesh%GetGlobalEdgeNumber(globalElement=globalElement, &
                                          islocal=islocal, &
                                          localEdgeNumber=localEdgeNumber)

CALL obj%GetEdgeDOF(globalEdge=globalEdge, ans=ans, tsize=tsize, &
                    islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetEdgeDOF2

!----------------------------------------------------------------------------
!                                                            GetTotalEdgeDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalEdgeDOF2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalEdgeDOF2()"
#endif
INTEGER(I4B) :: globalEdge

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

globalEdge = obj%mesh%GetGlobalEdgeNumber(globalElement=globalElement, &
                                          islocal=islocal, &
                                          localEdgeNumber=localEdgeNumber)
ans = obj%GetTotalEdgeDOF(globalEdge=globalEdge, islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalEdgeDOF2

!----------------------------------------------------------------------------
!                                                                 GetFaceDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFaceDOF1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetFaceDOF1()'
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = 0
DO ii = obj%faceIA(globalface), obj%faceIA(globalface + 1) - 1
  tsize = tsize + 1
  ans(tsize) = ii
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFaceDOF1

!----------------------------------------------------------------------------
!                                                            GetTotalFaceDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalFaceDOF1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalFaceDOF1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%faceIA(globalface + 1) - obj%faceIA(globalface)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalFaceDOF1

!----------------------------------------------------------------------------
!                                                                 GetFaceDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFaceDOF2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetFaceDOF2()'
#endif

INTEGER(I4B) :: globalFace

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

globalFace = obj%mesh%GetGlobalFaceNumber(globalElement=globalElement, &
                                          islocal=islocal, &
                                          localFaceNumber=localFaceNumber)

CALL obj%GetFaceDOF(globalFace=globalFace, ans=ans, tsize=tsize, &
                    islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFaceDOF2

!----------------------------------------------------------------------------
!                                                           GetTotalFaceDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalFaceDOF2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalFaceDOF2()"
#endif
INTEGER(I4B) :: globalFace

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

globalFace = obj%mesh%GetGlobalFaceNumber(globalElement=globalElement, &
                                          islocal=islocal, &
                                          localFaceNumber=localFaceNumber)
ans = obj%GetTotalFaceDOF(globalFace=globalFace, islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalFaceDOF2

!----------------------------------------------------------------------------
!                                                                 GetCellDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCellDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetCellDOF()"
#endif
INTEGER(I4B) :: ii, jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

jj = obj%mesh%GetLocalElemNumber(globalElement=globalCell, islocal=islocal)
tsize = 0
DO ii = obj%cellIA(jj), obj%cellIA(jj + 1) - 1
  tsize = tsize + 1
  ans(tsize) = ii
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetCellDOF

!----------------------------------------------------------------------------
!                                                            GetTotalCellDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalCellDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalCellDOF()"
#endif
INTEGER(I4B) :: jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

jj = obj%mesh%GetLocalElemNumber(globalElement=globalCell, islocal=islocal)
ans = obj%cellIA(jj + 1) - obj%cellIA(jj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalCellDOF

!----------------------------------------------------------------------------
!                                                     GetTotalVertexDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalVertexDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalVertexDOF()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%tNodes

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalVertexDOF

!----------------------------------------------------------------------------
!                                                           GetTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalDOF1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalDOF1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%tdof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalDOF1

!----------------------------------------------------------------------------
!                                                           GetTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalDOF2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetTotalDOF2()'
#endif

TYPE(ElemData_), POINTER :: elemdata
INTEGER(I4B) :: ii, jj, ent(4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

elemdata => obj%mesh%GetElemDataPointer(globalElement=globalElement, &
                                        islocal=islocal)

ans = 0
IF (obj%isBrokenSpace) THEN
  jj = ElemData_GetCell(elemdata, islocal=math%yes)
  ans = obj%cellIA(jj + 1) - obj%cellIA(jj)
ELSE
  ent = ElemData_GetTotalEntities(elemdata)
  ans = ElemData_GetTotalGlobalVertexNodes(elemdata)
  DO ii = 1, ent(2)
    jj = ElemData_GetEdge(elemdata, ii)
    ans = ans + obj%edgeIA(jj + 1) - obj%edgeIA(jj)
  END DO

  DO ii = 1, ent(3)
    jj = ElemData_GetFace(elemdata, ii)
    ans = ans + obj%faceIA(jj + 1) - obj%faceIA(jj)
  END DO

  jj = ElemData_GetCell(elemdata, islocal=math%yes)
  ans = ans + obj%cellIA(jj + 1) - obj%cellIA(jj)
END IF

elemdata => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalDOF2

!----------------------------------------------------------------------------
!                                                                GetTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalDOF3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetTotalDOF3()'
#endif

TYPE(ElemData_), POINTER :: elemdata
INTEGER(I4B) :: ii, jj
INTEGER(I4B) :: ent(4)
CHARACTER(1) :: opt0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = 0
opt0 = UpperCase(opt(1:1))

elemdata => obj%mesh%GetElemDataPointer(globalElement=globalElement, &
                                        isLocal=isLocal)

IF (obj%isBrokenSpace) THEN
  IF (opt0 .EQ. "C" .OR. opt0 .EQ. "A") THEN
    jj = ElemData_GetCell(elemdata, isLocal=math%yes)
    ans = obj%cellIA(jj + 1) - obj%cellIA(jj)
  END IF

ELSE
  ent = ElemData_GetTotalEntities(elemdata)

  SELECT CASE (opt0)
  CASE ('V')
    ans = ElemData_GetTotalGlobalVertexNodes(elemdata)

  CASE ('E')
    DO ii = 1, ent(2)
      jj = ElemData_GetEdge(elemdata, ii)
      ans = ans + obj%edgeIA(jj + 1) - obj%edgeIA(jj)
    END DO

  CASE ('F')
    DO ii = 1, ent(3)
      jj = ElemData_GetFace(elemdata, ii)
      ans = ans + obj%faceIA(jj + 1) - obj%faceIA(jj)
    END DO

  CASE ('C')
    jj = ElemData_GetCell(elemdata, islocal=math%yes)
    ans = ans + obj%cellIA(jj + 1) - obj%cellIA(jj)

  CASE DEFAULT
    ans = ElemData_GetTotalGlobalVertexNodes(elemdata)
    DO ii = 1, ent(2)
      jj = ElemData_GetEdge(elemdata, ii)
      ans = ans + obj%edgeIA(jj + 1) - obj%edgeIA(jj)
    END DO
    DO ii = 1, ent(3)
      jj = ElemData_GetFace(elemdata, ii)
      ans = ans + obj%faceIA(jj + 1) - obj%faceIA(jj)
    END DO
    jj = ElemData_GetCell(elemdata, islocal=math%yes)
    ans = ans + obj%cellIA(jj + 1) - obj%cellIA(jj)
  END SELECT
END IF

elemdata => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalDOF3

!----------------------------------------------------------------------------
!                                                         GetConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetConnectivity
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetConnectivity()'
#endif

INTEGER(I4B) :: tdof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tdof = obj%GetTotalDOF(globalElement=globalElement, isLocal=isLocal, &
                       opt=opt)

ALLOCATE (ans(tdof))

CALL obj%GetConnectivity_(ans=ans, tsize=tdof, opt=opt, &
                          globalElement=globalElement, islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetConnectivity

!----------------------------------------------------------------------------
!                                                           GetConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetConnectivity_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetConnectivity_()'
#endif

INTEGER(I4B) :: ent(4)
INTEGER(I4B) :: ii, jj, kk, a, b, localElement, tvertices, tcon
INTEGER(I4B) :: con(TypeMeshOpt%maxCon)
CHARACTER(1) :: opt0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

opt0 = UpperCase(opt(1:1))

tsize = 0
localElement = obj%mesh%GetLocalElemNumber(globalElement=globalElement, &
                                           islocal=islocal)

! In a broken space only Cell and All select DOFs, the block of the cell
IF (obj%isBrokenSpace) THEN

  IF (opt0 .EQ. "C" .OR. opt0 .EQ. "A") THEN
    CALL obj%GetCellDOF(globalCell=localElement, islocal=math%yes, &
                        ans=ans, tsize=tsize)
  END IF
  ! NOTE: In case of Vertex, Edge, and Face tsize = 0
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! following code handles the continuous spaces
CALL obj%mesh%GetConnectivity_(globalElement=localElement, &
                               islocal=math%yes, opt=opt0, tsize=tcon, &
                               ans=con)

SELECT CASE (opt0)
CASE ('V')
  tsize = obj%mesh%GetTotalVertexNodes(globalElement=localElement, &
                                       islocal=math%yes)
  DO ii = 1, tsize
    CALL obj%GetVertexDOF(globalNode=con(ii), ans=ans(ii:), tsize=kk, &
                          islocal=math%no)
  END DO

CASE ('E')
  jj = 1
  DO ii = 1, tcon
    CALL obj%GetEdgeDOF(globalEdge=con(ii), ans=ans(jj:), tsize=kk)
    jj = jj + kk
  END DO
  tsize = jj - 1

CASE ('F')
  jj = 1
  DO ii = 1, tcon
    CALL obj%GetFaceDOF(globalFace=con(ii), ans=ans(jj:), tsize=kk)
    jj = jj + kk
  END DO
  tsize = jj - 1

CASE ('C')
  jj = 1
  DO ii = 1, tcon
    CALL obj%GetCellDOF(globalCell=con(ii), ans=ans(jj:), tsize=kk, &
                        islocal=math%no)
    jj = jj + kk
  END DO
  tsize = jj - 1

CASE DEFAULT
  ent = obj%mesh%GetTotalEntities(globalElement=localElement, &
                                  islocal=math%yes)

  tvertices = obj%mesh%GetTotalVertexNodes(globalElement=localElement, &
                                           islocal=math%yes)

  a = 1
  b = ent(1)
  jj = 1
  DO ii = 1, tvertices
    CALL obj%GetVertexDOF(globalNode=con(ii), ans=ans(jj:), tsize=kk, &
                          islocal=math%no)
    jj = jj + kk
  END DO

  ! edges
  a = b + 1
  b = b + ent(2)
  DO ii = a, b
    CALL obj%GetEdgeDOF(globalEdge=con(ii), ans=ans(jj:), tsize=kk)
    jj = jj + kk
  END DO

  ! faces
  a = b + 1
  b = b + ent(3)
  DO ii = a, b
    CALL obj%GetFaceDOF(globalFace=con(ii), ans=ans(jj:), tsize=kk)
    jj = jj + kk
  END DO

  ! cells
  a = b + 1
  b = b + ent(4)
  DO ii = a, b
    CALL obj%GetCellDOF(globalCell=con(ii), ans=ans(jj:), tsize=kk, &
                        islocal=math%no)
    jj = jj + kk
  END DO

  tsize = jj - 1
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetConnectivity_

!----------------------------------------------------------------------------
!                                                           GetMeshPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMeshPointer
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetMeshPointer()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => obj%mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetMeshPointer

!----------------------------------------------------------------------------
!                                                           GetDomainPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDomainPointer
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetDomainPointer()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => obj%dom

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetDomainPointer

!----------------------------------------------------------------------------
!                                                       GetBaseInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBaseInterpolation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetBaseInterpolation()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%baseInterpolation

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetBaseInterpolation

!----------------------------------------------------------------------------
!                                                               GetCellOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCellOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetCellOrder()'
#endif

INTEGER(I4B) :: jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

jj = obj%mesh%GetLocalElemNumber(globalElement=globalElement, islocal=islocal)

ans(1) = obj%cellOrder(jj)
tsize = 1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetCellOrder

!----------------------------------------------------------------------------
!                                                               GetFaceOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFaceOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetFaceOrder()'
#endif

INTEGER(I4B) :: ii, jj, faceCon(ReferenceElementInfo%maxEdges)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

jj = &
  obj%mesh%GetLocalElemNumber(globalElement=globalElement, islocal=islocal)

CALL obj%mesh%GetConnectivity_(globalElement=jj, islocal=math%yes, &
                               ans=faceCon, tsize=ncol, opt="F")

nrow = 3

DO jj = 1, ncol
  ii = faceCon(jj)
  ans(1, jj) = obj%faceOrder(ii)
  ans(2:3, jj) = ans(1, jj)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFaceOrder

!----------------------------------------------------------------------------
!                                                               GetEdgeOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEdgeOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetEdgeOrder()'
#endif

INTEGER(I4B) :: ii, jj, edgeCon(ReferenceElementInfo%maxEdges)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

jj = &
  obj%mesh%GetLocalElemNumber(globalElement=globalElement, islocal=islocal)

CALL obj%mesh%GetConnectivity_(globalElement=jj, islocal=math%yes, &
                               ans=edgeCon, tsize=tsize, opt="E")

DO jj = 1, tsize
  ii = edgeCon(jj)
  ans(jj) = obj%EdgeOrder(ii)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetEdgeOrder

!----------------------------------------------------------------------------
!                                                                  GetOrders
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOrders
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetOrders()'
#endif

INTEGER(I4B) :: ii, localElement, tNodeOrder, cellCon(1), &
                faceCon(ReferenceElementInfo%maxEdges), &
                edgeCon(ReferenceElementInfo%maxEdges), &
                nodeCon(TypeMeshOpt%maxCon)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

localElement = obj%mesh%GetLocalElemNumber(globalElement=globalElement, &
                                           islocal=islocal)

CALL obj%mesh%GetConnectivity_(globalElement=localElement, &
                               islocal=math%yes, &
                               cellCon=cellCon, faceCon=faceCon, &
                               edgeCon=edgeCon, nodeCon=nodeCon, &
                               tCellCon=tCellOrder, tFaceCon=tFaceOrder, &
                               tEdgeCon=tEdgeOrder, tNodeCon=tNodeOrder)

DO ii = 1, tCellOrder
  cellOrder(ii) = obj%cellOrder(localElement)
END DO

IF (obj%isBrokenSpace) THEN
  DO ii = 1, tFaceOrder
    faceOrder(1:3, ii) = obj%cellOrder(localElement)
  END DO

  DO ii = 1, tEdgeOrder
    edgeOrder(ii) = obj%cellOrder(localElement)
  END DO

ELSE
  DO ii = 1, tFaceOrder
    faceOrder(1:3, ii) = obj%faceOrder(faceCon(ii))
  END DO

  DO ii = 1, tEdgeOrder
    edgeOrder(ii) = obj%edgeOrder(edgeCon(ii))
  END DO
END IF

CALL obj%mesh%GetOrientation(cellOrient=cellOrient, &
                             faceOrient=faceOrient, &
                             edgeOrient=edgeOrient, &
                             tCellOrient=tCellOrient, &
                             tFaceOrient=tFaceOrient, &
                             tEdgeOrient=tEdgeOrient, &
                             globalElement=localElement, &
                             islocal=math%yes)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetOrders

!----------------------------------------------------------------------------
!                                                   GetMaxTotalConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxTotalConnectivity
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetMaxTotalConnectivity()"
#endif

INTEGER(I4B) :: ii, telems, tdof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isMaxConSet) THEN
  ans = obj%maxCon

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

obj%isMaxConSet = math%yes

ans = 0
telems = obj%mesh%GetTotalElements()

DO ii = 1, telems
  tdof = obj%GetTotalDOF(globalElement=ii, isLocal=math%yes)
  ans = MAX(ans, tdof)
END DO

obj%maxCon = ans

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_GetMaxTotalConnectivity

!----------------------------------------------------------------------------
!                                                    GetTotalQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetTotalQuadraturePoints()'
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii, iel, cellOrder(3), tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

iel = obj%mesh%GetLocalElemNumber(globalElement=globalElement, &
                                  islocal=islocal)
ii = obj%mesh%GetElemTopologyIndx(globalElement=iel, islocal=math%yes)

#ifdef DEBUG_VER
isok = ii .NE. 0
CALL AssertError1(isok, myName, &
                  'Element topology index is not found')

isok = ASSOCIATED(obj%fe(ii)%ptr)
CALL AssertError1(isok, myName, &
                  'obj%fe('//ToString(ii)//')%ptr is not associated')
#endif

! Same quadrature order as in obj_SetFE
CALL obj%GetCellOrder(ans=cellOrder, tsize=tsize, globalElement=iel, &
                      islocal=math%yes)
cellOrder = cellOrder(1) * obj%scaleForQuadOrder

CALL obj%fe(ii)%ptr%SetQuadratureOrder(order=cellOrder)
ans = obj%fe(ii)%ptr%GetTotalQuadraturePoints()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalQuadraturePoints

!----------------------------------------------------------------------------
!                                                   GetTotalQuadraturePoints_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalQuadraturePoints_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetTotalQuadraturePoints_()'
#endif

INTEGER(I4B) :: iel
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = obj%mesh%GetTotalElements()

#ifdef DEBUG_VER
CALL AssertError3(tsize, SIZE(ans), myName, &
                  'ans is too small; a=tsize, b=SIZE(ans)')
#endif

DO iel = 1, tsize
  ans(iel) = 0
  isok = obj%mesh%IsElementActive(globalElement=iel, islocal=math%yes)
  IF (isok) THEN
    ans(iel) = obj%GetTotalQuadraturePoints(globalElement=iel, &
                                            islocal=math%yes)
  END IF
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalQuadraturePoints_

!----------------------------------------------------------------------------
!                                                 GetMaxTotalQuadraturePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxTotalQuadraturePoints
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetMaxTotalQuadraturePoints()'
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: ii, jj
INTEGER(I4B) :: cellOrder(1), tsize
CLASS(AbstractFE_), POINTER :: feptr

INTEGER(I4B) :: telements, iel

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isMaxQuadPointSet) THEN
  ans = obj%maxQuadPoint

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

obj%isMaxQuadPointSet = math%yes

ans = 0
telements = obj%mesh%GetTotalElements()

DO iel = 1, telements
  ii = obj%mesh%GetElemTopologyIndx(globalElement=iel, islocal=math%yes)

#ifdef DEBUG_VER
  isok = ii .NE. 0
  CALL AssertError1(isok, myName, &
                    'Element topology index is not found')

  isok = ASSOCIATED(obj%fe(ii)%ptr)
  CALL AssertError1(isok, myName, &
                    'obj%fe('//ToString(ii)//')%ptr is not associated')
#endif

  CALL obj%GetCellOrder(ans=cellOrder, tsize=tsize, globalElement=iel, &
                        islocal=math%yes)

  DO jj = 1, tsize
    cellOrder(jj) = cellOrder(jj) * obj%scaleForQuadOrder
  END DO

  feptr => obj%fe(ii)%ptr
  CALL feptr%SetQuadratureOrder(order=cellOrder(1:tsize))
  ans = MAX(ans, feptr%GetTotalQuadraturePoints())
  feptr => NULL()

END DO

obj%maxQuadPoint = ans

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetMaxTotalQuadraturePoints

!----------------------------------------------------------------------------
!                                                    GetQuadraturePointData_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePointData_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetQuadraturePointData_()'
INTEGER(I4B) :: maxNips
#endif

CLASS(AbstractFE_), POINTER :: feptr, geofeptr
TYPE(ElemShapeData_) :: elemsd, geoelemsd
TYPE(QuadraturePoint_) :: quad
REAL(DFP), ALLOCATABLE :: xij(:, :)
INTEGER(I4B) :: telements, iel, nrow, ncol, ips, nsd
LOGICAL(LGT) :: isok, isWeight

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

telements = obj%mesh%GetTotalElements()
isWeight = PRESENT(weight)

#ifdef DEBUG_VER
maxNips = obj%GetMaxTotalQuadraturePoints()

isok = ALL(SHAPE(coord) .GE. [3_I4B, maxNips, telements])
CALL AssertError1(isok, myName, &
                  'coord is too small; its size must be at least (3, '// &
                  ToString(maxNips)//', '//ToString(telements)//')')

isok = SIZE(nips) .GE. telements
CALL AssertError1(isok, myName, &
                  'nips is too small; its size must be at least '// &
                  ToString(telements))

IF (isWeight) THEN
  isok = ALL(SHAPE(weight) .GE. [maxNips, telements])
  CALL AssertError1(isok, myName, &
                    'weight is too small; its size must be at least ('// &
                    ToString(maxNips)//', '//ToString(telements)//')')
END IF
#endif

ALLOCATE (xij(3, geofedof%GetMaxTotalConnectivity()))

elemLoop: DO iel = 1, telements
  nips(iel) = 0
  coord(:, :, iel) = 0.0_DFP
  IF (isWeight) weight(:, iel) = 0.0_DFP

  isok = obj%mesh%IsElementActive(globalElement=iel, islocal=math%yes)
  IF (.NOT. isok) CYCLE elemLoop

  CALL obj%SetFE(globalElement=iel, islocal=math%yes)
  CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)

  feptr => obj%GetFEPointer(globalElement=iel, islocal=math%yes)
  geofeptr => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)

  CALL obj%mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                             globalElement=iel, islocal=math%yes)

  CALL feptr%GetGlobalElemShapeData2( &
    geofeptr=geofeptr, elemsd=elemsd, geoelemsd=geoelemsd, &
    xij=xij(1:nrow, 1:ncol), quad=quad)

  nips(iel) = elemsd%nips
  nsd = elemsd%nsd

  DO ips = 1, elemsd%nips
    coord(1:nsd, ips, iel) = elemsd%coord(1:nsd, ips)
  END DO

  IF (isWeight) THEN
    DO ips = 1, elemsd%nips
      weight(ips, iel) = elemsd%ws(ips) * elemsd%js(ips) * &
                         elemsd%thickness(ips)
    END DO
  END IF
END DO elemLoop

DEALLOCATE (xij)
NULLIFY (feptr, geofeptr)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetQuadraturePointData_

!----------------------------------------------------------------------------
!                                                      GetFacetConnectivity_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFacetConnectivity_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetFacetConnectivity_()'
#endif

INTEGER(I4B) :: ii, jj, kk, iedge, localElement, elemType, xidim, tVertices, &
                tEdges, con(TypeMeshOpt%maxCon), v1, v2, &
                edgeCon(2, ReferenceElementInfo%maxEdges), &
                faceCon(4, ReferenceElementInfo%maxFaces), &
                faceElemType(ReferenceElementInfo%maxFaces)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

localElement = obj%mesh%GetLocalElemNumber(globalElement=globalElement, &
                                           islocal=islocal)

IF (obj%isBrokenSpace) THEN
  ! A DG trace is evaluated from the complete owning-cell coefficient block.
  CALL obj%GetCellDOF(globalCell=localElement, islocal=math%yes, &
                      ans=ans, tsize=tsize)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

xidim = obj%mesh%GetXidimension()

! The vertices are the first nodes of a facet; a facet of a quadratic
! geometry has more nodes, which own no DOF
tVertices = xidim
IF (xidim .EQ. 3) THEN
  elemType = obj%mesh%GetElemTopology(globalElement=localElement, &
                                      islocal=math%yes)
  CALL RefElemGetGeoParam(elemType=elemType, tEdges=tEdges, &
                          edgeCon=edgeCon, faceCon=faceCon, &
                          faceElemType=faceElemType, order=math%one_i)
  IF (IsQuadrangle(faceElemType(localFaceNumber))) tVertices = 4
END IF

CALL obj%mesh%GetFacetConnectivity_(ans=con, tsize=kk, &
                                    globalElement=localElement, &
                                    islocal=math%yes, iface=localFaceNumber)

jj = 1
DO ii = 1, tVertices
  CALL obj%GetVertexDOF(globalNode=con(ii), ans=ans(jj:), tsize=kk, &
                        islocal=math%no)
  jj = jj + kk
END DO

! Edges of a face, in the order of its vertices: 1-2, 2-3, ..., n-1.
! The face functions of the finite elements use this order.
IF (xidim .EQ. 3) THEN
  DO ii = 1, tVertices
    v1 = faceCon(ii, localFaceNumber)
    v2 = faceCon(MOD(ii, tVertices) + 1, localFaceNumber)
    edge_loop: DO iedge = 1, tEdges
      isok = ANY(edgeCon(1:2, iedge) .EQ. v1) .AND. &
             ANY(edgeCon(1:2, iedge) .EQ. v2)
      IF (isok) EXIT edge_loop
    END DO edge_loop
    CALL obj%GetEdgeDOF(globalElement=localElement, islocal=math%yes, &
                        localEdgeNumber=iedge, ans=ans(jj:), tsize=kk)
    jj = jj + kk
  END DO
END IF

CALL obj%GetFaceDOF(ans=ans(jj:), tsize=kk, globalElement=localElement, &
                    islocal=math%yes, localFaceNumber=localFaceNumber)

tsize = jj + kk - 1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFacetConnectivity_

!----------------------------------------------------------------------------
!                                                               GetFEPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFEPointer
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = 'obj_GetFEPointer()'
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ii = obj%mesh%GetElemTopologyIndx(globalElement=globalElement, &
                                  islocal=islocal)

#ifdef DEBUG_VER
isok = ii .NE. 0
CALL AssertError1(isok, myName, &
                  'Element topology index is not found')

isok = ASSOCIATED(obj%fe(ii)%ptr)
CALL AssertError1(isok, myName, &
                  'obj%fe('//ToString(ii)//')%ptr is not associated')
#endif

ans => obj%fe(ii)%ptr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFEPointer

!----------------------------------------------------------------------------
!                                                         GetSumElemTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSumElemTotalDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSumElemTotalDOF()"
#endif

INTEGER(I4B) :: ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! caching sumElemTotalDOF
IF (.NOT. obj%isSumElemTotalDOFSet) THEN
  obj%isSumElemTotalDOFSet = math%yes
  obj%sumElemTotalDOF = math%zero_i
  loop1: DO ii = 1, obj%tCells
    isok = obj%mesh%IsElementActive(globalElement=ii, islocal=math%yes)
    IF (.NOT. isok) CYCLE loop1
    obj%sumElemTotalDOF = obj%sumElemTotalDOF + &
                          obj%GetTotalDOF(globalElement=ii, islocal=math%yes)
  END DO loop1
END IF

ans = obj%sumElemTotalDOF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetSumElemTotalDOF

!----------------------------------------------------------------------------
!                                                       GetTotalActiveCells
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalActiveCells
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetTotalActiveCells()"
#endif

INTEGER(I4B) :: ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! caching tActiveCells
IF (.NOT. obj%isTotalActiveCellsSet) THEN
  obj%isTotalActiveCellsSet = math%yes
  obj%tActiveCells = math%zero_i
  loop1: DO ii = 1, obj%tCells
    isok = obj%mesh%IsElementActive(globalElement=ii, islocal=math%yes)
    IF (.NOT. isok) CYCLE loop1
    obj%tActiveCells = obj%tActiveCells + 1
  END DO loop1
END IF

ans = obj%tActiveCells

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetTotalActiveCells

!----------------------------------------------------------------------------
!                                                           GetIsBrokenSpace
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetIsBrokenSpace
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetIsBrokenSpace()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%isBrokenSpace

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetIsBrokenSpace

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
