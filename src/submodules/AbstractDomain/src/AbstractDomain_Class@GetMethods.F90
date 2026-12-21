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

!> authors: Vikas Sharma, Ph. D.
! date: 18 June 2021
! summary: This submodule contains methods for domain object

SUBMODULE(AbstractDomain_Class) GetMethods
USE InputUtility, ONLY: Input
USE ReallocateUtility, ONLY: Reallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: Elemdata_meshID
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractDomain_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_IsInitiated()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%isInit

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                             IsNodePresent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsNodePresent
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_IsNodePresent()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = math%no
  meshptr => obj%GetMeshPointer()
  IF (ASSOCIATED(meshptr)) THEN
    ans = meshptr%IsNodePresent(globalNode=globalNode, islocal=islocal)
  END IF
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_IsNodePresent

!----------------------------------------------------------------------------
!                                                          isElementPresent
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElementPresent
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_IsElementPresent()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  ans = meshptr%IsElementPresent(globalElement=globalElement, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_IsElementPresent

!----------------------------------------------------------------------------
!                                                          GetConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetConnectivity
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetConnectivity()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  ans = meshptr%GetConnectivity(globalElement=globalElement, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetConnectivity

!----------------------------------------------------------------------------
!                                                                    GetNNE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNNE
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNNE()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  ans = meshptr%GetNNE(globalElement=globalElement, islocal=islocal)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNNE

!----------------------------------------------------------------------------
!                                                         GetNodeToElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeToElements1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeToElements1()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer()
  ans = meshptr%GetNodeToElements(globalNode=globalNode, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeToElements1

!----------------------------------------------------------------------------
!                                                         GetNodeToElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeToElements2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeToElements2()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer()
  ans = meshptr%GetNodeToElements(globalNode=globalNode, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeToElements2

!----------------------------------------------------------------------------
!                                                         GetNodeToElements_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeToElements1_
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeToElements1_()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer()
  CALL meshptr%GetNodeToElements_(globalNode=globalNode, &
                                  islocal=islocal, ans=ans, tsize=tsize)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeToElements1_

!----------------------------------------------------------------------------
!                                                         GetNodeToElements_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeToElements2_
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeToElements2_()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer()
  CALL meshptr%GetNodeToElements_(globalNode=globalNode, &
                                  islocal=islocal, ans=ans, tsize=tsize)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeToElements2_

!----------------------------------------------------------------------------
!                                                             GetTotalNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalNodes
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalNodes()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = 0
  meshptr => obj%GetMeshPointer(dim=dim)
  IF (ASSOCIATED(meshptr)) ans = meshptr%GetTotalNodes()
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalNodes

!----------------------------------------------------------------------------
!                                                                   tNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_tNodes1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_tNodes1()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%GetTotalNodes(DIM=DIM)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_tNodes1

!----------------------------------------------------------------------------
!                                                                   tNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_tNodes2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_tNodes2()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%GetTotalNodes()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_tNodes2

!----------------------------------------------------------------------------
!                                                           GetTotalElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalElements
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalElements()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  isok = PRESENT(entityNum)

  IF (isok) THEN
    ans = meshptr%GetTotalElements(meshid=entityNum)
  ELSE
    ans = meshptr%GetTotalElements()
  END IF

  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalElements

!----------------------------------------------------------------------------
!                                                                  tElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_tElements1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_tElements1()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%GetTotalElements()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_tElements1

!----------------------------------------------------------------------------
!                                                                  tElements
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_tElements2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_tElements2()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%GetTotalElements(DIM=DIM)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_tElements2

!----------------------------------------------------------------------------
!                                                           GetMaxNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_tElements3
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_tElements3()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%GetTotalElements(DIM=opt(1), entityNum=opt(2))

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_tElements3

!----------------------------------------------------------------------------
!                                                         GetLocalNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalNodeNumber1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetLocalNodeNumber1()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ans = meshptr%GetLocalNodeNumber(globalNode=globalNode, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetLocalNodeNumber1

!----------------------------------------------------------------------------
!                                                         GetLocalNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalNodeNumber2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetLocalNodeNumber2()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ans = meshptr%GetLocalNodeNumber(globalNode=globalNode, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetLocalNodeNumber2

!----------------------------------------------------------------------------
!                                                       GetGlobalNodeNumber
!----------------------------------------------------------------------------

! this is a pure method
MODULE PROCEDURE obj_GetGlobalNodeNumber1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalNodeNumber1()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ans = meshptr%GetGlobalNodeNumber(localNode=localNode)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetGlobalNodeNumber1

!----------------------------------------------------------------------------
!                                                         GetGlobalNodeNumber
!----------------------------------------------------------------------------

! this is a pure method
MODULE PROCEDURE obj_GetGlobalNodeNumber2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalNodeNumber2()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ans = meshptr%GetGlobalNodeNumber(localNode=localNode)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetGlobalNodeNumber2

!----------------------------------------------------------------------------
!                                                         GetTotalEntities
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalEntities
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalEntities()"
#endif
  INTEGER(I4B) :: dim0

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  dim0 = Input(option=dim, DEFAULT=obj%nsd)
  ans = obj%tEntities(dim0)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalEntities

!----------------------------------------------------------------------------
!                                                        GetTotalEntitiesList
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalEntitiesList
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalEntitiesList()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this method should be implemented by child class.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalEntitiesList

!----------------------------------------------------------------------------
!                                                           GetDimEntityNum
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDimEntityNum
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetDimEntityNum()"
#endif

  INTEGER(I4B) :: dim
  CLASS(AbstractMesh_), POINTER :: meshptr
  TYPE(ElemData_), POINTER :: elemptr
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = 0
  elemptr => NULL()

  ! one mesh per dimension holds all entities of that dimension; the
  ! entity of an element is its mesh id
  dimloop: DO dim = 0, obj%nsd

    meshptr => obj%GetMeshPointer(dim=dim)
    IF (.NOT. ASSOCIATED(meshptr)) CYCLE dimloop

    isok = meshptr%IsElementPresent(globalElement=globalElement, &
                                    islocal=islocal)
    IF (.NOT. isok) CYCLE dimloop

    elemptr => meshptr%GetElemDataPointer(globalElement=globalElement, &
                                          islocal=islocal)
    ans = [dim, Elemdata_meshID(elemptr)]
    EXIT dimloop

  END DO dimloop

  meshptr => NULL()
  elemptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetDimEntityNum

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeCoord1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeCoord1()"
#endif
  INTEGER(I4B) :: nrow, ncol

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  nrow = obj%nsd
  ncol = obj%GetTotalNodes(dim=dim)
  CALL Reallocate(nodeCoord, nrow, ncol)
  CALL obj%GetNodeCoord(nodeCoord=nodeCoord, nrow=nrow, ncol=ncol, &
                        dim=dim)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeCoord1

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeCoord2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeCoord2()"
#endif
  INTEGER(I4B) :: ii

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  nrow = obj%nsd
  ncol = SIZE(globalNode)

  DO ii = 1, ncol
    CALL obj%GetNodeCoord(nodeCoord=nodeCoord(:, ii), tsize=nrow, &
                          globalNode=globalNode(ii), islocal=islocal, &
                          dim=dim)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeCoord2

!----------------------------------------------------------------------------
!                                                         GetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeCoord3
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeCoord3()"
  LOGICAL(LGT) :: isok
#endif
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: jj
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

#ifdef DEBUG_VER
  isok = meshptr%IsNodePresent(globalNode=globalNode, islocal=islocal)
  CALL AssertError1(isok, myName, &
                    "the mesh of dimension dim does not have globalNode.")
#endif

  ! the mesh gives three values
  CALL meshptr%GetNodeCoord(nodeCoord=x, tsize=jj, globalNode=globalNode, &
                            islocal=islocal)
  tsize = obj%nsd
  nodeCoord(1:tsize) = x(1:tsize)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeCoord3

!----------------------------------------------------------------------------
!                                                               GetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeCoord4
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNodeCoord4()"
  LOGICAL(LGT) :: isok
#endif
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: ii, jj
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  nrow = obj%nsd
  ncol = meshptr%GetTotalNodes()

#ifdef DEBUG_VER
  CALL AssertError3(nrow, SIZE(nodeCoord, 1), myName, &
                    "rows of nodeCoord are not enough, a=nsd, " // &
                    "b=SIZE(nodeCoord, 1)")
  CALL AssertError3(ncol, SIZE(nodeCoord, 2), myName, &
                    "columns of nodeCoord are not enough, a=tNodes " // &
                    "of mesh, b=SIZE(nodeCoord, 2)")
#endif

  ! the mesh gives three values for each node
  DO ii = 1, ncol
    CALL meshptr%GetNodeCoord(nodeCoord=x, tsize=jj, globalNode=ii, &
                              islocal=math%yes)
    nodeCoord(1:nrow, ii) = x(1:nrow)
  END DO

  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNodeCoord4

!----------------------------------------------------------------------------
!                                                           GetNearestNode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNearestNode1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNearestNode1()"
  LOGICAL(LGT) :: isok
#endif
  REAL(DFP) :: x0(3)
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ! the mesh gives three values
  CALL meshptr%GetNearestNode(qv=qv, x=x0, globalNode=globalNode)
  x(1:obj%nsd) = x0(1:obj%nsd)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNearestNode1

!----------------------------------------------------------------------------
!                                                           GetNearestNode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNearestNode2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNearestNode2()"
  LOGICAL(LGT) :: isok
#endif
  REAL(DFP) :: x0(3, nn)
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ! the mesh gives three values for each node
  CALL meshptr%GetNearestNode(qv=qv, x=x0, globalNode=globalNode, nn=nn)
  x(1:obj%nsd, 1:nn) = x0(1:obj%nsd, 1:nn)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNearestNode2

!----------------------------------------------------------------------------
!                                                                   GetNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNptrs
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNptrs()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  ans = meshptr%GetNptrs()
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNptrs

!----------------------------------------------------------------------------
!                                                                   GetNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNptrs_
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNptrs_()"
#endif
  INTEGER(I4B) :: jj
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  CALL meshptr%GetNptrs_(ans=nptrs, tsize=jj)
  IF (PRESENT(tsize)) tsize = jj
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNptrs_

!----------------------------------------------------------------------------
!                                                                   GetNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInternalNptrs
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetInternalNptrs()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  ans = meshptr%GetInternalNptrs()
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetInternalNptrs

!----------------------------------------------------------------------------
!                                                             GetNptrsInBox
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNptrsInBox
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNptrsInBox()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  CALL meshptr%GetNptrsInBox(box=box, nptrs=nptrs, isStrict=isStrict)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNptrsInBox

!----------------------------------------------------------------------------
!                                                             GetNptrsInBox
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNptrsInBox_
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNptrsInBox_()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  CALL meshptr%GetNptrsInBox_(box=box, nptrs=nptrs, tnodes=tnodes, &
                              isStrict=isStrict)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNptrsInBox_

!----------------------------------------------------------------------------
!                                                             GetBoundingBox
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBoundingBox
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetBoundingBox()"
  LOGICAL(LGT) :: isok
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "the domain has no mesh of dimension dim.")
#endif

  ans = meshptr%GetBoundingBox()
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetBoundingBox

!----------------------------------------------------------------------------
!                                                                     GetNSD
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNSD
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetNSD()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%nsd

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetNSD

!----------------------------------------------------------------------------
!                                                           GetTotalMaterial
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalMaterial
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalMaterial()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = 0
  meshptr => obj%GetMeshPointer(DIM=DIM)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "meshptr is not initiated...")
#endif

  ans = meshptr%GetTotalMaterial(globalElement=globalElement, islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalMaterial

!----------------------------------------------------------------------------
!                                                                  GetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetParam
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetParam()"
#endif

  INTEGER(I4B) :: ii, jj
  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  IF (PRESENT(isInitiated)) isInitiated = obj%isInit
  IF (PRESENT(engine)) engine = obj%engine%chars()
  IF (PRESENT(majorVersion)) majorVersion = obj%majorVersion
  IF (PRESENT(minorVersion)) minorVersion = obj%minorVersion
  IF (PRESENT(version)) version = obj%version
  IF (PRESENT(nsd)) nsd = obj%nsd
  IF (PRESENT(maxNptrs)) maxNptrs = obj%maxNptrs
  IF (PRESENT(minNptrs)) minNptrs = obj%minNptrs
  IF (PRESENT(tNodes)) tNodes = obj%tNodes
  IF (PRESENT(isNodeNumberSparse)) isNodeNumberSparse = obj%isNodeNumberSparse
  IF (PRESENT(maxElemNum)) maxElemNum = obj%maxElemNum
  IF (PRESENT(minElemNum)) minElemNum = obj%minElemNum
  IF (PRESENT(isElemNumberSparse)) isElemNumberSparse = obj%isElemNumberSparse
  IF (PRESENT(tEntitiesForElements)) tEntitiesForElements = &
    obj%tEntitiesForElements
  IF (PRESENT(tEntitiesForNodes)) tEntitiesForNodes = obj%tEntitiesForNodes
  ! number of elements of each dimension, from the meshes
  IF (PRESENT(tElements)) THEN
    tElements = 0
    DO ii = 0, MIN(obj%nsd, 3_I4B)
      meshptr => obj%GetMeshPointer(DIM=ii)
      IF (ASSOCIATED(meshptr)) tElements(ii) = meshptr%GetTotalElements()
    END DO
    meshptr => NULL()
  END IF
  IF (PRESENT(tEntities)) tEntities = obj%tEntities
  IF (PRESENT(nodeCoord)) THEN
    CALL obj%GetNodeCoord(nodeCoord=nodeCoord, nrow=ii, ncol=jj)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetParam

!----------------------------------------------------------------------------
!                                                           GetMinElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMinElemNumber
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMinElemNumber()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%minElemNum

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetMinElemNumber

!----------------------------------------------------------------------------
!                                                           GetMaxElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxElemNumber
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMaxElemNumber()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%maxElemNum

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetMaxElemNumber

!----------------------------------------------------------------------------
!                                                           GetMinNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMinNodeNumber
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMinNodeNumber()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%minNptrs

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetMinNodeNumber

!----------------------------------------------------------------------------
!                                                           GetMaxNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxNodeNumber
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetMaxNodeNumber()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ans = obj%maxNptrs

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetMaxNodeNumber

!----------------------------------------------------------------------------
!                                                        GetGlobalEdgeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalEdgeNumber
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalEdgeNumber()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemented by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetGlobalEdgeNumber

!----------------------------------------------------------------------------
!                                                        GetGlobalFaceNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetGlobalFaceNumber
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetGlobalFaceNumber()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetGlobalFaceNumber

!----------------------------------------------------------------------------
!                                                        GetLocalElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalElemNumber1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetLocalElemNumber1()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetLocalElemNumber1

!----------------------------------------------------------------------------
!                                                        GetLocalElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetLocalElemNumber2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetLocalElemNumber2()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetLocalElemNumber2

!----------------------------------------------------------------------------
!                                                                GetElemData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemData
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetElemData()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetElemData

!----------------------------------------------------------------------------
!                                                                GetElemData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemDataPointer
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetElemDataPointer()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetElemDataPointer

!----------------------------------------------------------------------------
!                                                          GetConnectivity_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetConnectivity1_
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetConnectivity1_()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetConnectivity1_

!----------------------------------------------------------------------------
!                                                          GetConnectivity_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Getconnectivity2_
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_Getconnectivity2_()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_Getconnectivity2_

!----------------------------------------------------------------------------
!                                                         GetTotalVertexNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalVertexNodes1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalVertexNodes1()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalVertexNodes1

!----------------------------------------------------------------------------
!                                                         GetTotalVertexNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalVertexNodes2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetTotalVertexNodes2()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, &
                    "this routine should be implemeneted by child classes.")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetTotalVertexNodes2

!----------------------------------------------------------------------------
!                                                             GetOrientation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOrientation
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetOrientation()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  CALL meshptr%GetOrientation(cellOrient=cellOrient, &
                              faceOrient=faceOrient, &
                              edgeOrient=edgeOrient, &
                              tCellOrient=tCellOrient, &
                              tFaceOrient=tFaceOrient, &
                              tEdgeOrient=tEdgeOrient, &
                              globalElement=globalElement, &
                              islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetOrientation

!----------------------------------------------------------------------------
!                                                       GetElemTopologyIndx
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElemTopologyIndx
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_GetElemTopologyIndx()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)

  ans = meshptr%GetElemTopologyIndx(globalElement=globalElement, &
                                    islocal=islocal)

  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_GetElemTopologyIndx

!----------------------------------------------------------------------------
!                                                           IsElementActive
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElementActive
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_IsElementActive()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  ans = meshptr%IsElementActive(globalElement=globalElement, &
                                islocal=islocal)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_IsElementActive

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
