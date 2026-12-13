! This program is a part of EASIFEM library
! Copyright (C) (Since 2000)  Vikas Sharma, Ph.D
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

MODULE AbstractMeshUtility
USE BaseType, ONLY: TypeRefelemOpt
USE BaseType, ONLY: math => TypeMathOpt
USE CPUTime_Class, ONLY: CPUTime_
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: ElemDataPointer_
USE ElemData_Class, ONLY: TypeElem => TypeElemdataOpt
USE ElemData_Class, ONLY: DOMAIN_BOUNDARY_ELEMENT
USE ElemData_Class, ONLY: INTERNAL_ELEMENT
USE ElemData_Class, ONLY: ElemData_GetGlobalFaces
USE ExceptionHandler_Class, ONLY: e
USE FacetData_Class, ONLY: FacetData_
USE GlobalData, ONLY: DFP, I4B, LGT, stdout
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE
PRIVATE

PUBLIC :: InitiateElementToElements3D
PUBLIC :: InitiateElementToElements2D
PUBLIC :: InitiateElementToElements1D
PUBLIC :: GetFacetDataFromElemData

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractMeshUtility.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                  GetFacetDataFromElemData
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-04-14
! summary:  Gets the facet data from the data of one element
!
! Fills the entries of `facetData` for the facets of `elementData`.
! The global facet number of a facet is its index in `facetData`.
!
! The routine skips a facet that `masks` already marks.
! A facet shared by two elements gets filled once.
! The routine marks each facet it fills.
!
! See also: [[Help_GetFacetDataFromElemData]]

SUBROUTINE GetFacetDataFromElemData(elementData, facetData, masks, nsd)
  TYPE(ElemData_), INTENT(IN) :: elementData
  !! data of one element; its global faces must have values
  TYPE(FacetData_), INTENT(INOUT) :: facetData(:)
  !! facet data, one entry per global facet number of the mesh
  LOGICAL(LGT), INTENT(INOUT) :: masks(:)
  !! `.TRUE.` for the facets that are already filled, same size as `facetData`
  INTEGER(I4B), INTENT(IN) :: nsd
  !! spatial dimension; not used

  INTEGER(I4B) :: faces(32), tsize

  CALL ElemData_GetGlobalFaces(obj=elementData, ans=faces, tsize=tsize)
  ! now lets find the facets located on the DOMAIN_BOUNDARY_ELEMENT
  CALL Help_GetFacetDataFromElemData(elementData, facetData, masks, &
                                     faces(1:tsize))
END SUBROUTINE GetFacetDataFromElemData

!----------------------------------------------------------------------------
!                                             Help_GetFacetDataFromElemData
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Fills the facet data of one element
!
! Loops over the facets of `elementData` that are not yet marked in
! `masks`.
!
! 1. A facet in `elementData%boundaryData` becomes a
!    `DOMAIN_BOUNDARY_ELEMENT`.
!    The element is its master cell and it has no slave cell.
! 2. A facet in `elementData%globalElements` becomes an
!    `INTERNAL_ELEMENT`.
!    The element is its master cell.
!    The neighbour is its slave cell.
!
! The routine marks each filled facet in `masks`.
!
! @note
! `faces` is optional in the interface, but the routine always uses it.
! Pass it in every call.
! @endnote
!
! See also: [[GetFacetDataFromElemData]]

SUBROUTINE Help_GetFacetDataFromElemData(elementData, facetData, masks, faces)
  TYPE(ElemData_), INTENT(IN) :: elementData
  !! data of one element
  TYPE(FacetData_), INTENT(INOUT) :: facetData(:)
  !! facet data, one entry per global facet number of the mesh
  LOGICAL(LGT), INTENT(INOUT) :: masks(:)
  !! `.TRUE.` for the facets that are already filled, same size as `facetData`
  INTEGER(I4B), INTENT(IN), OPTIONAL :: faces(:)
  !! global facet numbers of the element, ordered by local facet number

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Help_GetFacetDataFromElemData()"
#endif
  INTEGER(I4B) :: ii, iface, tsize, jj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! now lets find the facets located on the DOMAIN_BOUNDARY_ELEMENT
  tsize = SIZE(elementData%boundaryData)
  loop1: DO ii = 1, tsize

    ! this is local face number in master cell
    jj = elementData%boundaryData(ii)

    ! this is global facet number in the mesh
    iface = faces(jj)

    ! do not count two times
    IF (masks(iface)) CYCLE loop1

    ! we have found the facet element so mark it.
    masks(iface) = math%yes

    ! all elements found in this loop are located inside the domain
    facetData(iface)%elementType = DOMAIN_BOUNDARY_ELEMENT
    facetData(iface)%masterCellNumber = elementData%globalElemNum
    facetData(iface)%masterLocalFacetID = jj

    facetData(iface)%slaveCellNumber = 0_I4B
    facetData(iface)%slaveLocalFacetID = 0_I4B

  END DO loop1

  tsize = SIZE(elementData%globalElements)

  loop2: DO ii = 1, tsize, 3

    ! this is local face number in master cell
    jj = elementData%globalElements(ii + 1)

    ! this is global facet number in the mesh
    iface = faces(jj)

    ! do not count two times
    IF (masks(iface)) CYCLE loop2

    ! we have found the facet element so mark it.
    masks(iface) = math%yes

    ! all elements found in this loop are located inside the domain
    facetData(iface)%elementType = INTERNAL_ELEMENT

    facetData(iface)%slaveCellNumber = elementData%globalElements(ii)
    facetData(iface)%slaveLocalFacetID = elementData%globalElements(ii + 2)

    facetData(iface)%masterCellNumber = elementData%globalElemNum
    facetData(iface)%masterLocalFacetID = jj

  END DO loop2

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Help_GetFacetDataFromElemData

!----------------------------------------------------------------------------
!                                               InitiateElementToElements3D
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finds the neighbours of each element in a 3D mesh
!
! Fills `globalElements` and `boundaryData` of every active element.
! Two elements are neighbours when they share a face.
!
! 1. `globalElements` gets three numbers per neighbour.
!    They are the neighbour, this element's local face
!    and the neighbour's local face.
! 2. `boundaryData` gets the local faces that have no neighbour.
! 3. `elementType` becomes `DOMAIN_BOUNDARY_ELEMENT` if the element has
!    such a face, and `INTERNAL_ELEMENT` otherwise.
!
! The routine skips inactive elements and leaves them unchanged.
!
! @note
! Each face must belong to at most two elements.
! @endnote
!
! See also: [[InitiateElementToElements1D]],
! [[InitiateElementToElements2D]]

SUBROUTINE InitiateElementToElements3D(elementData, tFaceInMesh, showTime)
  TYPE(ElemDataPointer_), INTENT(INOUT) :: elementData(:)
  !! pointers to the element data of the mesh, ordered by local element
  !! number; `globalFaces` of each element must have values
  INTEGER(I4B), INTENT(IN) :: tFaceInMesh
  !! total number of faces in the mesh; must be greater than zero
  LOGICAL(LGT), INTENT(IN) :: showTime
  !! if `.TRUE.`, a debug build displays the CPU time

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateElementToElements3D()"
  TYPE(CPUTime_) :: TypeCPUTime
#endif
  LOGICAL(LGT) :: problem, isok1, isok2, isbndy
  INTEGER(I4B) :: telems, iel, aint, bint, tfaces, ii, jj, &
                  temp1(3 * TypeRefelemOpt%maxFaces), cint, &
                  bndyflag(TypeRefelemOpt%maxFaces)
  INTEGER(I4B), ALLOCATABLE :: face2elem(:, :)
  LOGICAL(LGT), ALLOCATABLE :: amask(:)

#ifdef DEBUG_VER
  IF (showTime) CALL TypeCPUTime%SetStartTime()
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  problem = tFaceInMesh .EQ. 0
  IF (problem) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Total number of faces are zero.')
    RETURN
  END IF
#endif

  telems = SIZE(elementData)

  CALL Reallocate(face2elem, 4, tFaceInMesh)
  CALL Reallocate(amask, tFaceInMesh)
  amask = math%no

  loop1: DO iel = 1, telems

    problem = .NOT. elementData(iel)%ptr%isActive
    IF (problem) CYCLE loop1

    tfaces = SIZE(elementData(iel)%ptr%globalFaces)
    DO ii = 1, tfaces
      aint = ABS(elementData(iel)%ptr%globalFaces(ii))
      IF (amask(aint)) THEN
        face2elem(2, aint) = iel
        face2elem(4, aint) = ii
        amask(aint) = math%no
      ELSE
        face2elem(1, aint) = iel
        face2elem(3, aint) = ii
        amask(aint) = math%yes
      END IF
    END DO

  END DO loop1

  loop2: DO iel = 1, telems

    problem = .NOT. elementData(iel)%ptr%isActive
    IF (problem) CYCLE loop2

    tfaces = SIZE(elementData(iel)%ptr%globalFaces)
    jj = 0
    temp1 = 0
    bndyflag = 0
    DO ii = 1, tfaces
      aint = ABS(elementData(iel)%ptr%globalFaces(ii))
      bint = face2elem(1, aint)
      isok1 = bint .NE. iel
      isok2 = bint .NE. 0

      IF (amask(aint)) bndyflag(ii) = 1_I4B

      IF (isok1 .AND. isok2) THEN
        jj = jj + 1
        temp1(1 + (jj - 1) * 3) = elementData(bint)%ptr%globalElemNum
        temp1(2 + (jj - 1) * 3) = face2elem(4, aint)
        temp1(3 + (jj - 1) * 3) = face2elem(3, aint)

      ELSE
        cint = face2elem(2, aint)
        IF (cint .NE. 0) THEN
          jj = jj + 1
          temp1(1 + (jj - 1) * 3) = &
            elementData(cint)%ptr%globalElemNum
          temp1(2 + (jj - 1) * 3) = face2elem(3, aint)
          temp1(3 + (jj - 1) * 3) = face2elem(4, aint)
        END IF
      END IF
    END DO

    aint = jj * 3
    CALL Reallocate(elementData(iel)%ptr%globalElements, aint)
    elementData(iel)%ptr%globalElements = temp1(1:aint)

    aint = tfaces - jj
    CALL Reallocate(elementData(iel)%ptr%boundaryData, aint)
    isbndy = jj .NE. tfaces

    IF (isbndy) THEN
      elementData(iel)%ptr%elementType = TypeElem%domainBoundary
      jj = 0
      DO ii = 1, tfaces
        IF (bndyflag(ii) .NE. 0) THEN
          jj = jj + 1
          elementData(iel)%ptr%boundaryData(jj) = ii
        END IF
      END DO
    ELSE
      elementData(iel)%ptr%elementType = TypeElem%internal
    END IF

  END DO loop2

  IF (ALLOCATED(face2elem)) DEALLOCATE (face2elem)
  IF (ALLOCATED(amask)) DEALLOCATE (amask)

#ifdef DEBUG_VER
  IF (showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
  END IF
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE InitiateElementToElements3D

!----------------------------------------------------------------------------
!                                                InitiateElementToElements2D
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-19
! summary: Finds the neighbours of each element in a 2D mesh
!
! Fills `globalElements` and `boundaryData` of every active element.
! Two elements are neighbours when they share an edge.
! The edges of an element are its local facets.
!
! 1. `globalElements` gets three numbers per neighbour.
!    They are the neighbour, this element's local edge
!    and the neighbour's local edge.
! 2. `boundaryData` gets the local edges that have no neighbour.
! 3. `elementType` becomes `DOMAIN_BOUNDARY_ELEMENT` if the element has
!    such an edge, and `INTERNAL_ELEMENT` otherwise.
!
! The routine skips inactive elements and leaves them unchanged.
!
! @note
! Each element can have at most four edges.
! Each edge must belong to at most two elements.
! @endnote
!
! See also: [[InitiateElementToElements1D]],
! [[InitiateElementToElements3D]]

SUBROUTINE InitiateElementToElements2D(elementData, tEdgeInMesh, showTime)
  TYPE(ElemDataPointer_), INTENT(INOUT) :: elementData(:)
  !! pointers to the element data of the mesh, ordered by local element
  !! number; `globalEdges` of each element must have values
  INTEGER(I4B), INTENT(IN) :: tEdgeInMesh
  !! total number of edges in the mesh; must be greater than zero
  LOGICAL(LGT), INTENT(IN) :: showTime
  !! if `.TRUE.`, a debug build displays the CPU time

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateElementToElements2D()"
  TYPE(CPUTime_) :: TypeCPUTime
#endif
  LOGICAL(LGT) :: problem, isok1, isok2, isbndy
  INTEGER(I4B) :: telems, iel, aint, bint, tedges, ii, jj, temp1(3 * 4), &
                  cint, bndyflag(4)
  INTEGER(I4B), ALLOCATABLE :: edge2elem(:, :)
  LOGICAL(LGT), ALLOCATABLE :: amask(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  IF (showTime) CALL TypeCPUTime%SetStartTime()
#endif

#ifdef DEBUG_VER
  problem = tEdgeInMesh .EQ. 0
  IF (problem) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Total number of edges are zero.')
    RETURN
  END IF
#endif

  telems = SIZE(elementData)

  CALL Reallocate(edge2elem, 4, tEdgeInMesh)
  CALL Reallocate(amask, tEdgeInMesh)
  amask = math%no

  elemloop: DO iel = 1, telems

    problem = .NOT. elementData(iel)%ptr%isActive
    IF (problem) CYCLE elemloop

    tedges = SIZE(elementData(iel)%ptr%globalEdges)
    DO ii = 1, tedges
      aint = ABS(elementData(iel)%ptr%globalEdges(ii))
      IF (amask(aint)) THEN
        edge2elem(2, aint) = iel
        edge2elem(4, aint) = ii
        amask(aint) = math%no
      ELSE
        edge2elem(1, aint) = iel
        edge2elem(3, aint) = ii
        amask(aint) = math%yes
      END IF
    END DO

  END DO elemloop

  elemloop2: DO iel = 1, telems

    problem = .NOT. elementData(iel)%ptr%isActive
    IF (problem) CYCLE elemloop2

    tedges = SIZE(elementData(iel)%ptr%globalEdges)
    jj = 0
    temp1 = 0
    bndyflag = 0

    edgeloop2: DO ii = 1, tedges
      aint = ABS(elementData(iel)%ptr%globalEdges(ii))
      bint = edge2elem(1, aint)
      isok1 = bint .NE. iel
      isok2 = bint .NE. 0

      IF (amask(aint)) bndyflag(ii) = 1_I4B

      IF (isok1 .AND. isok2) THEN
        jj = jj + 1
        temp1(1 + (jj - 1) * 3) = elementData(bint)%ptr%globalElemNum
        temp1(2 + (jj - 1) * 3) = edge2elem(4, aint)
        temp1(3 + (jj - 1) * 3) = edge2elem(3, aint)

      ELSE
        cint = edge2elem(2, aint)
        IF (cint .NE. 0) THEN
          jj = jj + 1
          temp1(1 + (jj - 1) * 3) = elementData(cint)%ptr%globalElemNum
          temp1(2 + (jj - 1) * 3) = edge2elem(3, aint)
          temp1(3 + (jj - 1) * 3) = edge2elem(4, aint)
        END IF
      END IF

    END DO edgeloop2

    aint = jj * 3
    CALL Reallocate(elementData(iel)%ptr%globalElements, aint)
    elementData(iel)%ptr%globalElements = temp1(1:aint)

    aint = tedges - jj
    CALL Reallocate(elementData(iel)%ptr%boundaryData, aint)
    isbndy = jj .NE. tedges

    IF (isbndy) THEN
      elementData(iel)%ptr%elementType = TypeElem%domainBoundary
      jj = 0
      DO ii = 1, tedges
        IF (bndyflag(ii) .NE. 0) THEN
          jj = jj + 1
          elementData(iel)%ptr%boundaryData(jj) = ii
        END IF
      END DO
    ELSE
      elementData(iel)%ptr%elementType = TypeElem%internal
    END IF

  END DO elemloop2

  IF (ALLOCATED(amask)) DEALLOCATE (amask)
  IF (ALLOCATED(edge2elem)) DEALLOCATE (edge2elem)

#ifdef DEBUG_VER
  IF (showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
  END IF
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE InitiateElementToElements2D

!----------------------------------------------------------------------------
!                                               InitiateElementToElements1D
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finds the neighbours of each element in a 1D mesh
!
! Fills `globalElements` and `boundaryData` of every active element.
! Two line elements are neighbours when they share a node.
! The two nodes of an element are its two local facets.
!
! 1. `globalElements` gets three numbers per neighbour.
!    They are the neighbour, this element's local facet
!    and the neighbour's local facet.
! 2. `boundaryData` gets the local facets that have no neighbour.
! 3. `elementType` becomes `DOMAIN_BOUNDARY_ELEMENT` if the element has
!    such a facet, and `INTERNAL_ELEMENT` otherwise.
!
! The routine skips inactive elements and leaves them unchanged.
!
! @note
! Each node must belong to at most two elements.
! @endnote
!
! See also: [[InitiateElementToElements2D]],
! [[InitiateElementToElements3D]]

SUBROUTINE InitiateElementToElements1D(elementData, tNodesInMesh, &
                                       showTime, local_nptrs)
  TYPE(ElemDataPointer_), INTENT(INOUT) :: elementData(:)
  !! pointers to the element data of the mesh, ordered by local element
  !! number; each element has two nodes in `globalNodes`
  INTEGER(I4B), INTENT(IN) :: tNodesInMesh
  !! total number of nodes in the mesh; must be greater than zero
  LOGICAL(LGT), INTENT(IN) :: showTime
  !! if `.TRUE.`, a debug build displays the CPU time
  INTEGER(I4B), INTENT(IN) :: local_nptrs(:)
  !! maps a global node number to a local node number in
  !! `1:tNodesInMesh`

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateElementToElements1D()"
  TYPE(CPUTime_) :: TypeCPUTime
#endif

  LOGICAL(LGT) :: problem, isok1, isok2, isbndy
  INTEGER(I4B) :: telems, iel, aint, bint, tNodes, ii, jj, temp1(3 * 2), &
                  cint, bndyflag(2)
  INTEGER(I4B), ALLOCATABLE :: node2elem(:, :)
  LOGICAL(LGT), ALLOCATABLE :: amask(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  IF (showTime) CALL TypeCPUTime%SetStartTime()
#endif

#ifdef DEBUG_VER
  problem = tNodesInMesh .EQ. 0
  IF (problem) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Total number of nodes are zero.')
    RETURN
  END IF
#endif

  telems = SIZE(elementData)

  CALL Reallocate(node2elem, 4, tNodesInMesh)
  CALL Reallocate(amask, tNodesInMesh)
  amask = math%no

  elemloop: DO iel = 1, telems

    problem = .NOT. elementData(iel)%ptr%isActive
    IF (problem) CYCLE elemloop

    DO ii = 1, 2
      aint = elementData(iel)%ptr%globalNodes(ii)
      aint = local_nptrs(aint)
      IF (amask(aint)) THEN
        node2elem(2, aint) = iel
        node2elem(4, aint) = ii
        amask(aint) = math%no
      ELSE
        node2elem(1, aint) = iel
        node2elem(3, aint) = ii
        amask(aint) = math%yes
      END IF
    END DO

  END DO elemloop

  tNodes = 2
  elemloop2: DO iel = 1, telems

    problem = .NOT. elementData(iel)%ptr%isActive
    IF (problem) CYCLE elemloop2

    jj = 0
    temp1 = 0
    bndyflag = 0
    DO ii = 1, 2
      aint = elementData(iel)%ptr%globalNodes(ii)
      aint = local_nptrs(aint)
      bint = node2elem(1, aint)
      isok1 = bint .NE. iel
      isok2 = bint .NE. 0

      IF (amask(aint)) bndyflag(ii) = 1_I4B

      IF (isok1 .AND. isok2) THEN
        jj = jj + 1
        temp1(1 + (jj - 1) * 3) = elementData(bint)%ptr%globalElemNum
        temp1(2 + (jj - 1) * 3) = node2elem(4, aint)
        temp1(3 + (jj - 1) * 3) = node2elem(3, aint)

      ELSE
        cint = node2elem(2, aint)
        IF (cint .NE. 0) THEN
          jj = jj + 1
          temp1(1 + (jj - 1) * 3) = elementData(cint)%ptr%globalElemNum
          temp1(2 + (jj - 1) * 3) = node2elem(3, aint)
          temp1(3 + (jj - 1) * 3) = node2elem(4, aint)
        END IF
      END IF
    END DO

    aint = jj * 3
    CALL Reallocate(elementData(iel)%ptr%globalElements, aint)
    elementData(iel)%ptr%globalElements = temp1(1:aint)

    aint = tNodes - jj
    CALL Reallocate(elementData(iel)%ptr%boundaryData, aint)
    isbndy = jj .NE. tNodes

    IF (isbndy) THEN
      elementData(iel)%ptr%elementType = TypeElem%domainBoundary
      jj = 0
      DO ii = 1, tNodes
        IF (bndyflag(ii) .NE. 0) THEN
          jj = jj + 1
          elementData(iel)%ptr%boundaryData(jj) = ii
        END IF
      END DO
    ELSE
      elementData(iel)%ptr%elementType = TypeElem%internal
    END IF

  END DO elemloop2

  IF (ALLOCATED(amask)) DEALLOCATE (amask)
  IF (ALLOCATED(node2elem)) DEALLOCATE (node2elem)

#ifdef DEBUG_VER
  IF (showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
  END IF
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE InitiateElementToElements1D

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END MODULE AbstractMeshUtility
