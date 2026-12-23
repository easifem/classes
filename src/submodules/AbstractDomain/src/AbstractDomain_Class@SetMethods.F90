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

SUBMODULE(AbstractDomain_Class) SetMethods
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE CSRMatrix_Method, ONLY: CSRMatrix_SetSparsity => SetSparsity
USE CSRMatrix_Method, ONLY: CSRMatrix_GetMatrixProp => GetMatrixProp
USE Display_Method, ONLY: ToString, Display
USE ReallocateUtility, ONLY: Reallocate
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractDomain_Class@SetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               SetShowTime
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetShowTime
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetShowTime()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  obj%showTime = VALUE

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetShowTime

!----------------------------------------------------------------------------
!                                                               SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSparsity1()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError1(obj%isInit, myName, "obj is not initiated.")
#endif

  meshptr => obj%GetMeshPointer()
  CALL meshptr%SetSparsity(mat)
  CALL CSRMatrix_SetSparsity(mat)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetSparsity1

!----------------------------------------------------------------------------
!                                                               SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSparsity2()"
  INTEGER(I4B) :: ivar, tsize
  INTEGER(I4B), ALLOCATABLE :: nsd(:)
  LOGICAL(LGT) :: isok
#endif

  CHARACTER(:), ALLOCATABLE :: matProp

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

! Check if domains are associated and initiated
#ifdef DEBUG_VER
  tsize = SIZE(domains)
  CALL Reallocate(nsd, tsize)

  DO ivar = 1, tsize

    isok = ASSOCIATED(domains(ivar)%ptr)
    CALL AssertError1(isok, myName, &
                      'domains(' // Tostring(ivar) // ') NOT ASSOCIATED')

    isok = domains(ivar)%ptr%isInit
    CALL AssertError1(isok, myName, &
                      'domains(' // Tostring(ivar) // ') NOT Initiated.')

    nsd(ivar) = domains(ivar)%ptr%GetNSD()

  END DO

! NSD of all domains should be identical
  isok = ALL(nsd .EQ. nsd(1))
  CALL AssertError1(isok, myName, &
                    'It seems that nsd of domains are not same.')

  DEALLOCATE(nsd)
#endif

  matProp = CSRMatrix_GetMatrixProp(mat)

  IF (matProp .EQ. "RECTANGLE") THEN
#ifdef DEBUG_VER
    CALL AssertError2(SIZE(domains), 2, myName, &
                      "a RECTANGLE matrix needs two domains, " // &
                      "a=SIZE(domains), b=2")
#endif
    CALL part2_obj_Set_sparsity2(domains=domains, mat=mat)
  ELSE
    CALL part1_obj_Set_sparsity2(domains=domains, mat=mat)
  END IF

  matProp = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif

END PROCEDURE obj_SetSparsity2

!----------------------------------------------------------------------------
!                                                   part1_obj_Set_sparsity2
!----------------------------------------------------------------------------

SUBROUTINE part1_obj_Set_sparsity2(domains, mat)
  CLASS(AbstractDomainPointer_), INTENT(IN) :: domains(:)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "part1_obj_Set_sparsity2()"
#endif
  INTEGER(I4B) :: ivar, jvar
  CLASS(AbstractDomain_), POINTER :: rowDomain, colDomain
  CLASS(AbstractMesh_), POINTER :: rowMesh, colMesh
  TYPE(FEDomainConnectivity_) :: domainConn
  INTEGER(I4B), POINTER :: nodeToNode(:)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  ! nullify first for safety
  rowMesh => NULL()
  colMesh => NULL()
  rowDomain => NULL()
  colDomain => NULL()

  DO ivar = 1, SIZE(domains)

    rowDomain => domains(ivar)%ptr
    isok = ASSOCIATED(rowDomain)
    IF (.NOT. isok) CYCLE

    rowMesh => rowDomain%GetMeshPointer(DIM=rowDomain%GetNSD())
    isok = ASSOCIATED(rowMesh)
    IF (.NOT. isok) CYCLE
    IF (rowMesh%isEmpty()) CYCLE

    DO jvar = 1, SIZE(domains)

      colDomain => domains(jvar)%ptr
      isok = ASSOCIATED(colDomain)
      IF (.NOT. isok) CYCLE

      colMesh => colDomain%GetMeshPointer(DIM=colDomain%GetNSD())
      isok = ASSOCIATED(colMesh)
      IF (.NOT. isok) CYCLE
      IF (colMesh%isEmpty()) CYCLE

      CALL domainConn%DEALLOCATE()
      CALL domainConn%InitiateNodeToNodeData(domain1=rowDomain, &
                                             domain2=colDomain)
      nodeToNode => domainConn%GetNodeToNodePointer()

      CALL rowMesh%SetSparsity(mat=mat, colMesh=colMesh, &
                               nodeToNode=nodeToNode, ivar=ivar, jvar=jvar)

    END DO
  END DO

  CALL CSRMatrix_SetSparsity(mat)

  NULLIFY(rowMesh, colMesh, rowDomain, colDomain, nodeToNode)

  CALL domainConn%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE part1_obj_Set_sparsity2

!----------------------------------------------------------------------------
!                                                   part2_obj_Set_sparsity2
!----------------------------------------------------------------------------

SUBROUTINE part2_obj_Set_sparsity2(domains, mat)
  CLASS(AbstractDomainPointer_), INTENT(IN) :: domains(:)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "part2_obj_Set_sparsity2()"
#endif
  INTEGER(I4B), PARAMETER :: ivar = 1, jvar = 1
  CLASS(AbstractMesh_), POINTER :: rowMesh, colMesh
  CLASS(AbstractDomain_), POINTER :: rowDomain, colDomain
  TYPE(FEDomainConnectivity_) :: domainConn
  INTEGER(I4B), POINTER :: nodeToNode(:)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  rowDomain => NULL()
  colDomain => NULL()
  rowDomain => domains(1)%ptr
  colDomain => domains(2)%ptr

#ifdef DEBUG_VER
  isok = ASSOCIATED(rowDomain)
  CALL AssertError1(isok, myName, &
                    "rowDomain is not associated.")

  isok = ASSOCIATED(colDomain)
  CALL AssertError1(isok, myName, &
                    "colDomain is not associated.")
#endif

  rowMesh => NULL()
  colMesh => NULL()
  rowMesh => rowDomain%GetMeshPointer()
  colMesh => colDomain%GetMeshPointer()

#ifdef DEBUG_VER
  isok = ASSOCIATED(rowMesh)
  CALL AssertError1(isok, myName, &
                    "rowMesh is not associated.")

  isok = ASSOCIATED(colMesh)
  CALL AssertError1(isok, myName, &
                    "colMesh is not associated.")
#endif

  CALL domainConn%InitiateNodeToNodeData(domain1=rowDomain, &
                                         domain2=colDomain)
  nodeToNode => domainConn%GetNodeToNodePointer()

  CALL rowMesh%SetSparsity(mat=mat, colMesh=colMesh, &
                           nodeToNode=nodeToNode, ivar=ivar, &
                           jvar=jvar)

  CALL CSRMatrix_SetSparsity(mat)

  NULLIFY(rowMesh, colMesh, rowDomain, colDomain, nodeToNode)

  CALL domainConn%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END SUBROUTINE part2_obj_Set_sparsity2

!----------------------------------------------------------------------------
!                                                           SetTotalMedium
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTotalMedium
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetTotalMedium()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)
  CALL meshptr%SetTotalMedium(n)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetTotalMedium

!----------------------------------------------------------------------------
!                                                                   SetMedium
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetMaterial
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetMaterial()"
#endif

  CLASS(AbstractMesh_), POINTER :: meshptr
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  meshptr => obj%GetMeshPointer(DIM=DIM)

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, &
                    "meshptr is not associated.")
#endif

  CALL meshptr%SetMaterial(medium=medium, material=material, &
                           entityNum=entityNum)
  meshptr => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetMaterial

!----------------------------------------------------------------------------
!                                                              SetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetNodeCoord
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetNodeCoord()"
#endif
  CLASS(AbstractMesh_), POINTER :: meshptr, lowmesh
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  INTEGER(I4B), ALLOCATABLE :: nptrs(:)
  INTEGER(I4B) :: idim, ii, jj, kk, tnodes, nsd
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  nsd = obj%nsd
  meshptr => obj%GetMeshPointer()

#ifdef DEBUG_VER
  isok = ASSOCIATED(meshptr)
  CALL AssertError1(isok, myName, "the domain is not initiated.")

  CALL AssertError3(nsd, SIZE(nodeCoord, 1), myName, &
                    "rows of nodeCoord are not enough, a=nsd, " // &
                    "b=SIZE(nodeCoord, 1)")

  CALL AssertError2(SIZE(nodeCoord, 2), meshptr%GetTotalNodes(), myName, &
                    "a=ncol in nodeCoord, b=total nodes of the nsd mesh")
#endif

  CALL meshptr%SetNodeCoord(nodeCoord=nodeCoord, scale=scale, &
                            addContribution=addContribution)

  ! Each mesh has its own copy of the coordinates. A node has the same global
  ! number in all meshes.
  DO idim = nsd - 1, 0, -1
    lowmesh => obj%GetMeshPointer(dim=idim)
    tnodes = lowmesh%GetTotalNodes()
    ALLOCATE (xij(nsd, tnodes), nptrs(tnodes))

    jj = 0
    nodeloop: DO ii = 1, tnodes
      kk = lowmesh%GetGlobalNodeNumber(localNode=ii)
      isok = meshptr%IsNodePresent(globalNode=kk)
      IF (.NOT. isok) CYCLE nodeloop

      jj = jj + 1
      nptrs(jj) = ii
      kk = meshptr%GetLocalNodeNumber(globalNode=kk)
      xij(1:nsd, jj) = nodeCoord(1:nsd, kk)
    END DO nodeloop

    IF (jj .GT. 0) THEN
      CALL lowmesh%SetNodeCoord(nodeCoord=xij(:, 1:jj), &
                                globalNode=nptrs(1:jj), islocal=math%yes, &
                                scale=scale, addContribution=addContribution)
    END IF

    DEALLOCATE (xij, nptrs)
  END DO

  NULLIFY (meshptr, lowmesh)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetNodeCoord

!----------------------------------------------------------------------------
!                                                                 SetQuality
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuality
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuality()"
LOGICAL(LGT) :: isok
#endif

CLASS(AbstractMesh_), POINTER :: meshptr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInit, myName, "obj is not initiated.")
#endif

meshptr => obj%GetMeshPointer(dim=dim)

#ifdef DEBUG_VER
isok = ASSOCIATED(meshptr)
CALL AssertError1(isok, myName, "The domain has no mesh of dimension dim.")
#endif

CALL meshptr%SetQuality(measures=measures, max_measures=max_measures, &
                        min_measures=min_measures)
meshptr => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetQuality

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
