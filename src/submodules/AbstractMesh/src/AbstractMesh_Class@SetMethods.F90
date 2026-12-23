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

SUBMODULE(AbstractMesh_Class) SetMethods
USE BoundingBox_Method, ONLY: DeallocateBox => DEALLOCATE
USE BoundingBox_Method, ONLY: OPERATOR(.Xmin.)
USE BoundingBox_Method, ONLY: OPERATOR(.Ymin.)
USE BoundingBox_Method, ONLY: OPERATOR(.Zmin.)
USE BoundingBox_Method, ONLY: OPERATOR(.Xmax.)
USE BoundingBox_Method, ONLY: OPERATOR(.Ymax.)
USE BoundingBox_Method, ONLY: OPERATOR(.Zmax.)
USE CSRMatrix_Method, ONLY: SetSparsity
USE FacetData_Class, ONLY: FacetData_SetParam
USE ElemData_Class, ONLY: ElemData_SetTotalMedium
USE ElemData_Class, ONLY: ElemData_Set
USE InputUtility, ONLY: Input
USE NodeData_Class, ONLY: NodeData_GetNodeCoord
USE NodeData_Class, ONLY: NodeData_SetNodeCoord
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypeMeshOpt
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferenceElement_Method, ONLY: ReferenceElement_Pointer
USE ReferenceElement_Method, ONLY: ReferenceElementDeallocate => DEALLOCATE
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractMesh_Class@SetMethods.F90"
#endif
CONTAINS

!----------------------------------------------------------------------------
!                                                             SetShowTime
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
!                                                               SetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetNodeCoord1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetNodeCoord1()"
#endif
  INTEGER(I4B) :: ii

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL AssertError2(SIZE(nodeCoord, 2), obj%tNodes, myName, &
                    "a=ncol in nodeCoord, b=total nodes of the mesh")
#endif

  CALL obj%SetNodeCoord(nodeCoord=nodeCoord, &
                        globalNode=[(ii, ii=1, obj%tNodes)], &
                        islocal=math%yes, scale=scale, &
                        addContribution=addContribution)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetNodeCoord1

!----------------------------------------------------------------------------
!                                                               SetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetNodeCoord2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetNodeCoord2()"
  LOGICAL(LGT) :: isok
#endif
  TYPE(BoundingBox_) :: box
  REAL(DFP) :: x(3), scale0
  INTEGER(I4B) :: ii, jj, nsd, tsize
  LOGICAL(LGT) :: add0

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  scale0 = Input(option=scale, DEFAULT=math%one)
  add0 = Input(option=addContribution, DEFAULT=math%no)
  nsd = obj%nsd

#ifdef DEBUG_VER
  CALL AssertError3(nsd, SIZE(nodeCoord, 1), myName, &
                    "rows of nodeCoord are not enough, a=nsd, "// &
                    "b=SIZE(nodeCoord, 1)")
  CALL AssertError3(SIZE(globalNode), SIZE(nodeCoord, 2), myName, &
                    "columns of nodeCoord are not enough, "// &
                    "a=SIZE(globalNode), b=SIZE(nodeCoord, 2)")
  isok = ALL(obj%IsNodePresent(globalNode=globalNode, islocal=islocal))
  CALL AssertError1(isok, myName, &
                    "a node of globalNode is not in the mesh")
#endif

  DO ii = 1, SIZE(globalNode)
    jj = obj%GetLocalNodeNumber(globalNode(ii), islocal=islocal)
    CALL NodeData_GetNodeCoord(obj=obj%nodeData(jj)%ptr, ans=x, tsize=tsize)

    IF (add0) THEN
      x(1:nsd) = x(1:nsd) + scale0 * nodeCoord(1:nsd, ii)
    ELSE
      x(1:nsd) = nodeCoord(1:nsd, ii)
    END IF

    CALL NodeData_SetNodeCoord(obj=obj%nodeData(jj)%ptr, ans=x)
  END DO

  ! the search tree and the bounding box belong to the old coordinates
  CALL obj%DeallocateKdtree()
  box = obj%GetBoundingBox()
  CALL obj%SetBoundingBox(box=box)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetNodeCoord2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetBoundingBox1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetBoundingBox1()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  obj%minX = (.Xmin.box)
  obj%minY = (.Ymin.box)
  obj%minZ = (.Zmin.box)
  obj%maxX = (.Xmax.box)
  obj%maxY = (.Ymax.box)
  obj%maxZ = (.Zmax.box)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetBoundingBox1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetBoundingBox2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetBoundingBox2()"
#endif

  TYPE(BoundingBox_) :: box

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  box = obj%GetBoundingBox(nodes=nodes, local_nptrs=local_nptrs)
  CALL obj%SetBoundingBox(box=box)
  CALL DeallocateBox(box)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetBoundingBox2

!----------------------------------------------------------------------------
!                                                                setSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSparsity1()"
#endif
  INTEGER(I4B) :: tsize
  LOGICAL(LGT) :: problem
  INTEGER(I4B) :: i, j, k, tNodes, ii
  INTEGER(I4B) :: n2n(TypeMeshOpt%maxNodeToNode)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER

  IF (.NOT. obj%isInitiated) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: Mesh data is not initiated, " // &
                      "first initiate")
    RETURN
  END IF

  tsize = obj%GetTotalElements()
  problem = tsize .EQ. 0_I4B
  IF (problem) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        '[INTERNAL ERROR] :: Empty mesh found, returning')
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                            '[END] ')
#endif

    RETURN
  END IF

#endif

! check
  problem = .NOT. obj%isNodeToNodesInitiated
  IF (problem) CALL obj%InitiateNodeToNodes()

  tNodes = obj%GetTotalNodes()

! TODO:
! Use openmp parallel loop
! make n2n a variable, each thread has its own copy of n2n
! each thread will call setSparsity with its own copy of n2n

  loop1: DO i = 1, tNodes
    j = obj%GetglobalNodeNumber(localNode=i)
    k = localNodeNumber(j)

    IF (k .EQ. 0) CYCLE loop1

    CALL obj%GetNodeToNodes_(globalNode=i, includeSelf=.TRUE., &
                             ans=n2n, tsize=tsize, islocal=.TRUE.)

    DO ii = 1, tsize
      n2n(ii) = localNodeNumber(n2n(ii))
    END DO

    CALL SetSparsity(obj=mat, row=k, col=n2n(1:tsize))

  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetSparsity1

!----------------------------------------------------------------------------
!                                                                setSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSparsity2()"
#endif
  LOGICAL(LGT) :: problem
  INTEGER(I4B) :: i, j, tNodes, tsize
  INTEGER(I4B) :: n2n(TypeMeshOpt%maxNodeToNode)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START]')
#endif

#ifdef DEBUG_VER

  IF (.NOT. obj%isInitiated) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: Mesh data is not initiated, " // &
                      "first initiate")
    RETURN
  END IF

  tsize = obj%GetTotalElements()
  problem = tsize .EQ. 0_I4B
  IF (problem) THEN
    CALL e%RaiseWarning(modName // '::' // myName // ' - ' // &
                        '[INTERNAL ERROR] :: Empty mesh found, returning')
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                            '[END] ')
#endif

    RETURN
  END IF

#endif

  problem = .NOT. obj%isNodeToNodesInitiated
  IF (problem) CALL obj%InitiateNodeToNodes()

  tNodes = obj%GetTotalNodes()

  DO i = 1, tNodes

    j = obj%GetglobalNodeNumber(localNode=i)

    CALL obj%GetNodeToNodes_(globalNode=i, includeSelf=.TRUE., &
                             ans=n2n, tsize=tsize, islocal=.TRUE.)

    CALL SetSparsity(obj=mat, row=j, col=n2n(1:tsize))

  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetSparsity2

!----------------------------------------------------------------------------
!                                                               SetSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity3
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSparsity3()"
#endif
  LOGICAL(LGT) :: problem, isok

  INTEGER(I4B) :: n2n(TypeMeshOpt%maxNodeToNode), tsize, ii, &
    temp(TypeMeshOpt%maxNodeToNode), ll, jj, kk

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  IF (.NOT. obj%isInitiated) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: Mesh data is not initiated, " // &
                      "first initiate")
    RETURN
  END IF

  IF (.NOT. colMesh%isInitiated) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: colMesh data is not " // &
                      "initiated, first initiate")
    RETURN
  END IF

  problem = SIZE(nodeToNode) .NE. obj%maxNptrs
  IF (problem) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: SIZE(nodeToNode) .NE. " // &
                      "obj%maxNptrs")
    RETURN
  END IF
#endif

! check
  IF (.NOT. obj%isNodeToNodesInitiated) CALL obj%InitiateNodeToNodes()

  loop1: DO ii = 1, obj%tNodes

    CALL obj%GetNodeToNodes_(globalNode=ii, includeSelf=.TRUE., &
                             ans=n2n, tsize=tsize, islocal=.TRUE.)
    !! n2n(1) will contains the global node for ii

    ll = 0
    DO jj = 1, tsize
      kk = nodeToNode(n2n(jj))
      isok = colMesh%IsNodePresent(globalNode=kk, islocal=.FALSE.)

      IF (isok) THEN
        ll = ll + 1
        temp(ll) = kk
      END IF

    END DO

    IF (ll .EQ. 0) CYCLE loop1

    CALL SetSparsity(obj=mat, row=n2n(1), col=temp(1:ll), ivar=ivar, &
                     jvar=jvar)

  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif

END PROCEDURE obj_SetSparsity3

!----------------------------------------------------------------------------
!                                                                setSparsity
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetSparsity4
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetSparsity4()"
#endif
  LOGICAL(LGT) :: isok

  INTEGER(I4B) :: n2n(TypeMeshOpt%maxNodeToNode), tsize, ii, &
    temp(TypeMeshOpt%maxNodeToNode), ll, jj, kk, row

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  IF (.NOT. obj%isInitiated) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: Mesh data is not initiated, " // &
                      "first initiate")
    RETURN
  END IF

  IF (.NOT. colMesh%isInitiated) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: colMesh data is not " // &
                      "initiated, first initiate")
    RETURN
  END IF

  isok = SIZE(nodeToNode) .GE. obj%GetMaxNodeNumber()
  IF (.NOT. isok) THEN
    CALL e%RaiseError(modName // "::" // myName // " - " // &
                      "[INTERNAL ERROR] :: SIZE( nodeToNode ) .LT. " // &
                      "obj%maxNptrs " // "[easifemClasses ISSUE#63]")
    RETURN
  END IF
#endif

  isok = obj%isNodeToNodesInitiated
  IF (.NOT. isok) CALL obj%InitiateNodeToNodes()

  loop1: DO ii = 1, obj%tNodes

    CALL obj%GetNodeToNodes_(globalNode=ii, includeSelf=.TRUE., &
                             ans=n2n, tsize=tsize, islocal=.TRUE.)
    !! n2n(1) will contains the global node for ii
    row = rowGlobalToLocalNodeNum(n2n(1))

    ll = 0
    DO jj = 1, tsize
      kk = nodeToNode(n2n(jj))
      isok = colMesh%IsNodePresent(globalNode=kk, islocal=.FALSE.)

      IF (isok) THEN
        ll = ll + 1
        temp(ll) = kk
      END IF

    END DO

    DO jj = 1, ll
      temp(jj) = colGlobalToLocalNodeNum(temp(jj))
    END DO

    IF (ll .EQ. 0) CYCLE loop1
    CALL SetSparsity(obj=Mat, row=row, col=temp(1:ll), ivar=ivar, jvar=jvar)

  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif

END PROCEDURE obj_SetSparsity4

!----------------------------------------------------------------------------
!                                                           SetTotalMedium
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTotalMedium1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetTotalMedium1()"
#endif

  INTEGER(I4B) :: iel

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  iel = obj%GetLocalElemNumber(globalelement, islocal=islocal)
  CALL ElemData_SetTotalMedium(obj%elementData(iel)%ptr, n=n)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetTotalMedium1

!----------------------------------------------------------------------------
!                                                           SetTotalMedium
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTotalMedium2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetTotalMedium2()"
#endif

  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  loop1: DO ii = 1, obj%tElements
    isok = obj%elementData(ii)%ptr%isActive
    IF (.NOT. isok) CYCLE loop1
    CALL ElemData_SetTotalMedium(obj%elementData(ii)%ptr, n=n)
  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetTotalMedium2

!----------------------------------------------------------------------------
!                                                                setMaterial
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetMaterial1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetMaterial1()"
#endif

  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

! start a loop of obj%elementData with ii = 1, size(obj%elementData)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  loop1: DO ii = 1, obj%tElements
    isok = obj%elementData(ii)%ptr%isActive
    IF (.NOT. isok) CYCLE loop1

    ! if obj%elementData(ii)%ptr%meshID is equal to entityNum then
    ! set %material(medium) = material
    isok = obj%elementData(ii)%ptr%meshID .EQ. entityNum
    IF (isok) THEN
      CALL ElemData_Set(obj%elementData(ii)%ptr, material=material, &
                        medium=medium)
    END IF

  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetMaterial1

!----------------------------------------------------------------------------
!                                                                setMaterial
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetMaterial2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetMaterial2()"
#endif

  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

! start a loop of obj%elementData with ii = 1, size(obj%elementData)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  loop1: DO ii = 1, obj%tElements
    isok = obj%elementData(ii)%ptr%isActive
    IF (.NOT. isok) CYCLE loop1
    CALL ElemData_Set(obj%elementData(ii)%ptr, material=material, &
                      medium=medium)
  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetMaterial2

!----------------------------------------------------------------------------
!                                                                SetMaterial
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetMaterial3
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetMaterial3()"
#endif

  INTEGER(I4B) :: iel

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  iel = obj%GetLocalElemNumber(globalElement=globalElement, &
                               islocal=islocal)

  CALL ElemData_Set(obj%elementData(iel)%ptr, material=material, &
                    medium=medium)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetMaterial3

!----------------------------------------------------------------------------
!                                                        SetFacetElementType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFacetElementType
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetFacetElementType()"
#endif

  INTEGER(I4B) :: localElem

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  localElem = obj%GetLocalElemNumber(globalElement=globalElement, &
                                     islocal=islocal)
  obj%elementData(localElem)%ptr%elementType = facetElementType

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetFacetElementType

!----------------------------------------------------------------------------
!                                                              SetQuality
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetQuality
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetQuality()"
#endif

CLASS(ReferenceElement_), POINTER :: refelem
REAL(DFP), ALLOCATABLE :: xij(:, :)
REAL(DFP) :: ans
INTEGER(I4B) :: iel, ii, tMeasures, nrow, ncol, topoName, &
                oldTopoName, nsd
LOGICAL(LGT) :: isok, isFirst, isFlat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tMeasures = SIZE(measures)

#ifdef DEBUG_VER
isok = SIZE(max_measures) .GE. tMeasures .AND. &
       SIZE(min_measures) .GE. tMeasures
CALL AssertError1(isok, myName, &
                  "max_measures and min_measures should have at least "// &
                  "SIZE(measures) entries.")
#endif

max_measures = math%zero
min_measures = math%zero
CALL Reallocate(obj%quality, tMeasures, obj%tElements)
CALL Reallocate(xij, 3, obj%maxNNE)

refelem => NULL()
oldTopoName = -1
isFirst = .TRUE.
isFlat = .FALSE.

elemLoop: DO iel = 1, obj%tElements
  isok = obj%IsElementActive(globalElement=iel, islocal=math%yes)
  IF (.NOT. isok) CYCLE elemLoop

  topoName = obj%GetElemTopology(globalElement=iel, islocal=math%yes)

  ! The first order element is enough, because the measures use only the
  ! vertices. Make it when the element shape changes.
  IF (topoName .NE. oldTopoName) THEN
    CALL FreeRefElem()
    ! ElementQuality uses only x and y of a triangle, so a triangle in 3D is
    ! first placed in a plane
    isFlat = topoName .EQ. TypeElemNameOpt%triangle .AND. obj%nsd .EQ. 3
    nsd = obj%nsd
    IF (isFlat) nsd = 2
    refelem => ReferenceElement_Pointer( &
               xidim=obj%xidim, nsd=nsd, elemType=topoName, &
               ipType=TypeInterpolationOpt%equidistance)
    oldTopoName = topoName

#ifdef DEBUG_VER
    isok = ASSOCIATED(refelem)
    CALL AssertError1(isok, myName, "The element shape is not supported.")
#endif
  END IF

#ifdef DEBUG_VER
  isok = topoName .NE. TypeElemNameOpt%triangle .OR. &
         ALL(measures .NE. QualityMeasure%ScaledJacobian)
  CALL AssertError1(isok, myName, &
                    "ScaledJacobian is not available for triangles.")
#endif

  CALL obj%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                        globalElement=iel, islocal=math%yes)
  IF (isFlat) CALL FlattenTriangle()

  DO ii = 1, tMeasures
    ans = ElementQuality(refelem=refelem, xij=xij(1:3, 1:ncol), &
                         measure=measures(ii))
    obj%quality(ii, iel) = ans

    IF (isFirst) THEN
      max_measures(ii) = ans
      min_measures(ii) = ans
    ELSE
      max_measures(ii) = MAX(max_measures(ii), ans)
      min_measures(ii) = MIN(min_measures(ii), ans)
    END IF
  END DO

  isFirst = .FALSE.
END DO elemLoop

CALL FreeRefElem()
DEALLOCATE (xij)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

SUBROUTINE FreeRefElem()
  IF (ASSOCIATED(refelem)) THEN
    CALL ReferenceElementDeallocate(refelem)
    DEALLOCATE (refelem)
  END IF
  refelem => NULL()
END SUBROUTINE FreeRefElem

! Place the triangle in the x-y plane: vertex 1 at the origin and vertex 2 on
! the x axis. This is a rigid motion, so the measures do not change.
SUBROUTINE FlattenTriangle()
  REAL(DFP) :: a(3), b(3), la, bx

  a = xij(1:3, 2) - xij(1:3, 1)
  b = xij(1:3, 3) - xij(1:3, 1)
  la = NORM2(a)
  bx = math%zero
  IF (la .GT. math%zero) bx = DOT_PRODUCT(a, b) / la
  IF (la .GT. math%zero) b = b - bx * a / la

  xij(1:3, 1:3) = math%zero
  xij(1, 2) = la
  xij(1, 3) = bx
  xij(2, 3) = NORM2(b)
END SUBROUTINE FlattenTriangle

END PROCEDURE obj_SetQuality

!----------------------------------------------------------------------------
!                                                                 SetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetParam
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetParam()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  IF (PRESENT(isInitiated)) obj%isInitiated = isInitiated

  IF (PRESENT(isNodeToElementsInitiated)) obj%isNodeToElementsInitiated = &
    isNodeToElementsInitiated

  IF (PRESENT(isNodeToNodesInitiated)) obj%isNodeToNodesInitiated = &
    isNodeToNodesInitiated

  IF (PRESENT(isExtraNodeToNodesInitiated)) obj%isExtraNodeToNodesInitiated &
    = isExtraNodeToNodesInitiated

  IF (PRESENT(isElementToElementsInitiated)) THEN
    obj%isElementToElementsInitiated = isElementToElementsInitiated
  END IF

  IF (PRESENT(isBoundaryDataInitiated)) obj%isBoundaryDataInitiated = &
    isBoundaryDataInitiated

  IF (PRESENT(isFacetDataInitiated)) obj%isFacetDataInitiated = &
    isFacetDataInitiated

  IF (PRESENT(uid)) obj%uid = uid

  IF (PRESENT(xidim)) obj%xidim = xidim

  IF (PRESENT(tElements_topology_wise)) THEN
    obj%tElements_topology_wise = tElements_topology_wise
  END IF

  IF (PRESENT(tElemTopologies)) obj%tElemTopologies = tElemTopologies

  IF (PRESENT(elemTopologies)) obj%elemTopologies = elemTopologies

  IF (PRESENT(nsd)) obj%nsd = nsd

  IF (PRESENT(maxNptrs)) obj%maxNptrs = maxNptrs

  IF (PRESENT(minNptrs)) obj%minNptrs = minNptrs

  IF (PRESENT(maxElemNum)) obj%maxElemNum = maxElemNum

  IF (PRESENT(minElemNum)) obj%minElemNum = minElemNum

  IF (PRESENT(tNodes)) obj%tNodes = tNodes

  IF (PRESENT(tElements)) obj%tElements = tElements

  IF (PRESENT(minX)) obj%minX = minX

  IF (PRESENT(minY)) obj%minY = minY

  IF (PRESENT(minZ)) obj%minZ = minZ

  IF (PRESENT(maxX)) obj%maxX = maxX

  IF (PRESENT(maxY)) obj%maxY = maxY

  IF (PRESENT(maxZ)) obj%maxZ = maxZ

  IF (PRESENT(x)) obj%x = x

  IF (PRESENT(y)) obj%y = y

  IF (PRESENT(z)) obj%z = z

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetParam

!----------------------------------------------------------------------------
!                                                   SetBoundaryFacetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFacetParam
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_SetFacetParam()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL FacetData_SetParam(obj=obj%facetData(facetElement), &
                          elementType=elementType)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_SetFacetParam

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
