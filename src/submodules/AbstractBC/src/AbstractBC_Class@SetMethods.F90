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

SUBMODULE(AbstractBC_Class) SetMethods
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: TypeMeshOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: CHAR_LF
USE IntegerUtility, ONLY: RemoveDuplicates_
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractBC_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                      SetConstantNodalValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetConstantNodalValue
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetConstantNodalValue()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%nrow = math%one_i
obj%ncol = math%one_i
CALL Reallocate(obj%nodalValue, obj%nrow, obj%ncol)
obj%nodalValue = val
obj%isUserFunction = math%no
obj%isUseExternal = math%no
obj%nodalValueType = fevaropt%constant

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetConstantNodalValue

!----------------------------------------------------------------------------
!                                                             SetUserFunction
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetUserFunction
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetUserFunction()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL SetFuncPointer(obj=obj, val=val)
obj%isUserFunction = math%yes
obj%isUseExternal = math%no

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif

END PROCEDURE obj_SetUserFunction

!----------------------------------------------------------------------------
!                                                             SetFuncPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Point obj%func to val and free the old function
!
! `obj` owns its function. The old function is freed, unless it is `val`
! itself.

SUBROUTINE SetFuncPointer(obj, val)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  !! Abstract boundary condition
  TYPE(UserFunction_), TARGET, INTENT(IN) :: val
  !! The new user function

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetFuncPointer()"
#endif

  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = ASSOCIATED(obj%func)
  IF (isok) isok = .NOT. ASSOCIATED(obj%func, val)
  IF (isok) THEN
    CALL obj%func%DEALLOCATE()
    DEALLOCATE (obj%func)
  END IF

  obj%func => val

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SetFuncPointer

!----------------------------------------------------------------------------
!                                                           SetNodalValueType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetNodalValueType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetNodalValueType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

obj%nodalValueType = val

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_SetNodalValueType

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set()"
#endif

LOGICAL(LGT) :: abool
INTEGER(I4B) :: acase

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL SetCheckError(obj, constantNodalValue, spaceNodalValue, &
                   timeNodalValue, spaceTimeNodalValue, userFunction)
#endif

abool = (.NOT. obj%isUserFunction) .AND. (.NOT. obj%isUseExternal)

acase = 0
IF (abool) THEN
  IF (PRESENT(constantNodalValue)) THEN
    acase = 1
  ELSE IF (PRESENT(spaceNodalValue)) THEN
    acase = 2
  ELSEIF (PRESENT(timeNodalValue)) THEN
    acase = 3
  ELSEIF (PRESENT(spaceTimeNodalValue)) THEN
    acase = 4
  END IF

ELSE

  IF (obj%isUserFunction .AND. PRESENT(userFunction)) THEN
    acase = 5
  END IF

END IF

SELECT CASE (acase)
CASE (1)
  ! constantNodalValue
  obj%nrow = 1
  obj%ncol = 1
  CALL Reallocate(obj%nodalvalue, obj%nrow, obj%ncol)
  obj%nodalvalue(1:obj%nrow, 1:obj%ncol) = constantNodalValue

CASE (2)
  ! spaceNodalValue
  obj%nrow = SIZE(spaceNodalValue, 1)
  obj%ncol = 1
  CALL Reallocate(obj%nodalvalue, obj%nrow, obj%ncol)
  obj%nodalvalue(1:obj%nrow, 1) = spaceNodalValue

CASE (3)
  ! timeNodalValue
  obj%nrow = SIZE(timeNodalValue)
  obj%ncol = 1

  CALL Reallocate(obj%nodalvalue, obj%nrow, obj%ncol)
  obj%nodalvalue(1:obj%nrow, 1) = timeNodalValue

CASE (4)
  obj%nrow = SIZE(spaceTimeNodalValue, 1)
  obj%ncol = SIZE(spaceTimeNodalValue, 2)
  CALL Reallocate(obj%NodalValue, obj%nrow, obj%ncol)
  obj%nodalvalue(1:obj%nrow, 1:obj%ncol) = spaceTimeNodalValue

CASE (5)
  CALL SetFuncPointer(obj=obj, val=userFunction)

CASE DEFAULT

#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: Invalid case')
#endif

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_Set

!----------------------------------------------------------------------------
!                                                               SetCheckError
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
SUBROUTINE SetCheckError(obj, constantNodalValue, spaceNodalValue, &
                         timeNodalValue, spaceTimeNodalValue, &
                         userFunction)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj
  REAL(DFP), OPTIONAL, INTENT(IN) :: constantNodalValue
  REAL(DFP), OPTIONAL, INTENT(IN) :: spaceNodalValue(:)
  REAL(DFP), OPTIONAL, INTENT(IN) :: timeNodalValue(:)
  REAL(DFP), OPTIONAL, INTENT(IN) :: spaceTimeNodalValue(:, :)
  TYPE(UserFunction_), TARGET, OPTIONAL, INTENT(IN) :: userFunction

  ! Internal variables
  CHARACTER(*), PARAMETER :: myname = "SetCheckError()"

  LOGICAL(LGT) :: isConstVal, isSpaceVal, isTimeVal, isSTVal, &
                  isUserFunction, bool1, bool2, notFunc_notExt, isok

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')

  CALL AssertError1(obj%isInit, myName, &
                    "AbstractBC_ object is not initiated")

  notFunc_notExt = (.NOT. obj%isUserFunction) .AND. (.NOT. obj%isUseExternal)

  isUserFunction = PRESENT(userFunction)
  isConstVal = PRESENT(constantNodalValue)
  isSpaceVal = PRESENT(spaceNodalValue)
  isTimeVal = PRESENT(timeNodalValue)
  isSTVal = PRESENT(spaceTimeNodalValue)

  isok = notFunc_notExt .AND. isUserFunction
  IF (isok) THEN
    CALL AssertError1(math%no, myName, &
      "AbstractBC_::obj is initiated with &
                      &useFunction=.FALSE. and isUseExternal=.FALSE. &
                      &So you cannot provide userFunction.")
  END IF

  bool1 = notFunc_notExt .AND. isConstVal
  bool2 = bool1 .AND. (obj%nodalValueType .NE. TypeFEVariableOpt%constant)
  IF (bool2) THEN
    CALL AssertError1(math%no, myName, &
      "AbstractBC_::obj is not initiated &
                    &with nodalValueType=Constant &
                    &So, constantNodalValue cannot be present.")
  END IF

  !! spaceNodalValue
  bool1 = notFunc_notExt .AND. isSpaceVal
  bool2 = bool1 .AND. (obj%nodalValueType .NE. TypeFEVariableOpt%space)
  IF (bool2) THEN
    CALL AssertError1(math%no, myName, &
      "AbstractBC_::obj is not initiated &
                        &with nodalValueType=Space. So, spaceNodalValue &
                        &cannot be present.")
  END IF

  bool1 = notFunc_notExt .AND. isTimeVal
  bool2 = bool1 .AND. (obj%nodalValueType .NE. TypeFEVariableOpt%time)
  IF (bool2) THEN
    CALL AssertError1(math%no, myName, &
      "AbstractBC_::obj is not initiated &
                      &with nodalValueType=Time. So, timeNodalValue &
                      &cannot be present.")
  END IF

  bool1 = notFunc_notExt .AND. isSTVal
  bool2 = bool1 .AND. (obj%nodalValueType .NE. TypeFeVariableOpt%spacetime)
  IF (bool2) THEN
    CALL AssertError1(math%no, myName, &
      "AbstractBC_::obj is not initiated with &
                      &nodalValueType=SpaceTime So, spaceTimeNodalValue &
                      &cannot be present")
  END IF

  IF (isUserFunction) THEN
    bool1 = obj%isUserFunction
    CALL AssertError1(bool1, myName, &
      "AbstractBC_::obj is not correctly initiated &
                      &for userFunction")
  END IF

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
END SUBROUTINE SetCheckError
#endif

!----------------------------------------------------------------------------
!                                                 SetElemToLocalBoundary
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElemToLocalBoundary
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElemToLocalBoundary()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL set_elem_to_faces(obj)
CALL set_elem_to_edges(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetElemToLocalBoundary

!----------------------------------------------------------------------------
!                                                          set_elem_to_faces
!----------------------------------------------------------------------------

SUBROUTINE set_elem_to_faces(obj)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "set_elem_to_faces()"
#endif

  LOGICAL(LGT), PARAMETER :: onlyBoundaryElement = .TRUE., yes = .TRUE., &
                             no = .FALSE.

  ! INTEGER(I4B), PARAMETER :: expandFactor = 2

  INTEGER(I4B) :: ii, jj, nsd, tsize, indx(4), tbndy, maxnode2elem, &
                  localFaceNumber, localCellNumber
  CLASS(AbstractMesh_), POINTER :: bmesh, cmesh
  INTEGER(I4B), ALLOCATABLE :: bndy2cell(:), bndy_con(:), n2e(:), &
                               cell_con(:)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (obj%isElemToFace) THEN

#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'obj%isElemToFace is already .true., so nothing to do')
#endif

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  isok = ASSOCIATED(obj%dom)
  CALL AssertError1(isok, myName, "dom is not associated")
#endif

  obj%isElemToFace = .TRUE.
  nsd = obj%dom%GetNSD()

  tbndy = 0
  IF (nsd .GE. 2) THEN
    tbndy = obj%boundary%GetTotalElemNum(dim=nsd - 1, dom=obj%dom)
  END IF

  isok = tbndy .EQ. 0

  IF (isok) THEN
    obj%tElemToFace = 0
    CALL Reallocate(obj%elemToFace, 0, 0)
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  cmesh => obj%dom%GetMeshPointer(dim=nsd)
  maxnode2elem = cmesh%GetMaxNodeToElements()

#ifdef DEBUG_VER
  isok = maxnode2elem .NE. 0
  CALL AssertError1(isok, myName, "maxNodeToElements from mesh is zero")
#endif

  ALLOCATE (n2e(maxnode2elem))

  bmesh => obj%dom%GetMeshPointer(dim=nsd - 1)

  indx = 0

  ! Global numbers of the selected elements. An element can be selected by
  ! mesh ID, element number and box, but it must be used once
  ALLOCATE (bndy2cell(tbndy))
  CALL obj%boundary%GetElemNum(dim=nsd - 1, dom=obj%dom, ans=bndy2cell, &
                               tsize=tsize)
  CALL RemoveDuplicates_(obj=bndy2cell(1:tsize), tsize=tbndy, isSorted=no)

  CALL Reallocate(obj%elemToFace, 2, tbndy)
  obj%tElemToFace = tbndy

  tsize = cmesh%GetMaxNNE()

#ifdef DEBUG_VER
  isok = tsize .NE. 0
  CALL AssertError1(isok, myName, "maxNNE from mesh is zero")
#endif

  ALLOCATE (bndy_con(tsize), cell_con(tsize))

  ! info: Now we start a loop over all boundary elements
  boundary_loop: DO ii = 1, tbndy

    ! info: Here we are getting connectivity of boundary elements
    !       only vertex connectivity is needed
    !       here islocal is set to no because bndy2cell has global numbers
    CALL bmesh%GetConnectivity_(globalElement=bndy2cell(ii), &
                                ans=bndy_con, tsize=indx(3), &
                                islocal=no, opt="V")

    isok = indx(3) .EQ. 0
    IF (isok) CYCLE boundary_loop

    !info: select a vertex node of boundary element, say, bndy_con(1)
    !      and get all elements connected to this node in cell mesh
    !      here islocal is set to no because globalNode is not local
    CALL cmesh%GetNodeToElements_(ans=n2e, tsize=indx(4), &
                                  globalNode=bndy_con(1), islocal=no)

    !info: now we start a new loop over all elements in n2e
    node_to_element_loop: DO jj = 1, indx(4)
      ! todo: we can check if the element is active or not

      localCellNumber = cmesh%GetLocalElemNumber(globalElement=n2e(jj))

#ifdef DEBUG_VER
      isok = localCellNumber .NE. 0
      CALL AssertError1(isok, myName, "found localCellNumber is zero")
#endif

      CALL cmesh%FindFace(globalElement=localCellNumber, &
                          faceCon=bndy_con(1:indx(3)), &
                          isFace=isok, islocal=yes, &
                          localFaceNumber=localFaceNumber, &
                          onlyBoundaryElement=onlyBoundaryElement)

      IF (isok) THEN
        obj%elemToFace(1, ii) = localCellNumber
        obj%elemToFace(2, ii) = localFaceNumber
        EXIT node_to_element_loop
      END IF

    END DO node_to_element_loop

#ifdef DEBUG_VER
    isok = obj%elemToFace(1, ii) .NE. 0
    CALL AssertError1(isok, myName, &
                      "boundary element "//ToString(bndy2cell(ii))// &
                      " is not a face of a cell; is the mesh conforming?")
#endif

  END DO boundary_loop

  IF (ALLOCATED(n2e)) DEALLOCATE (n2e)
  IF (ALLOCATED(bndy_con)) DEALLOCATE (bndy_con)
  IF (ALLOCATED(cell_con)) DEALLOCATE (cell_con)
  IF (ALLOCATED(bndy2cell)) DEALLOCATE (bndy2cell)
  bmesh => NULL()
  cmesh => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE set_elem_to_faces

!----------------------------------------------------------------------------
!                                                          set_elem_to_edges
!----------------------------------------------------------------------------

SUBROUTINE set_elem_to_edges(obj)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "set_elem_to_edges()"
#endif

  LOGICAL(LGT), PARAMETER :: onlyBoundaryElement = .TRUE., yes = .TRUE., &
                             no = .FALSE.
  INTEGER(I4B), PARAMETER :: dim = 1

  ! INTEGER(I4B), PARAMETER :: expandFactor = 2

  INTEGER(I4B) :: ii, jj, tsize, indx(4), tbndy, maxnode2elem, &
                  localEdgeNumber, localCellNumber, nsd
  CLASS(AbstractMesh_), POINTER :: bmesh, cmesh
  INTEGER(I4B), ALLOCATABLE :: bndy2cell(:), bndy_con(:), n2e(:), &
                               cell_con(:)
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (obj%isElemToEdge) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  isok = ASSOCIATED(obj%dom)
  CALL AssertError1(isok, myName, "dom is not associated")
#endif

  obj%isElemToEdge = .TRUE.

  nsd = obj%dom%GetNSD()

  tbndy = 0
  IF (nsd .EQ. 3) THEN
    tbndy = obj%boundary%GetTotalElemNum(dim=dim, dom=obj%dom)
  END IF

  isok = tbndy .EQ. 0

  IF (isok) THEN
    obj%tElemToEdge = 0
    CALL Reallocate(obj%elemToEdge, 0, 0)
    ! In 3D the edges of the boundary faces also hold DOFs
    IF (nsd .EQ. 3) CALL add_face_edges(obj)
    IF (ALLOCATED(n2e)) DEALLOCATE (n2e)
    IF (ALLOCATED(bndy_con)) DEALLOCATE (bndy_con)
    IF (ALLOCATED(cell_con)) DEALLOCATE (cell_con)
    IF (ALLOCATED(bndy2cell)) DEALLOCATE (bndy2cell)
    bmesh => NULL()
    cmesh => NULL()

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  cmesh => obj%dom%GetMeshPointer(dim=nsd)
  maxnode2elem = cmesh%GetMaxNodeToElements()
  ALLOCATE (n2e(maxnode2elem))

  bmesh => obj%dom%GetMeshPointer(dim=dim)

  indx = 0

  ! Global numbers of the selected elements. An element can be selected by
  ! mesh ID, element number and box, but it must be used once
  ALLOCATE (bndy2cell(tbndy))
  CALL obj%boundary%GetElemNum(dim=dim, dom=obj%dom, ans=bndy2cell, &
                               tsize=tsize)
  CALL RemoveDuplicates_(obj=bndy2cell(1:tsize), tsize=tbndy, isSorted=no)

  CALL Reallocate(obj%elemToEdge, 2, tbndy)
  obj%tElemToEdge = tbndy

  tsize = cmesh%GetMaxNNE()
  ALLOCATE (bndy_con(tsize), cell_con(tsize))

  ! INFO: A loop over all boundary elements
  boundary_loop: DO ii = 1, tbndy

    CALL bmesh%GetConnectivity_(globalElement=bndy2cell(ii), &
                                ans=bndy_con, tsize=indx(3), &
                                islocal=no, opt="V")

    isok = indx(3) .NE. 0
    IF (.NOT. isok) CYCLE boundary_loop

    !INFO: select a node, bndy_con(1)
    CALL cmesh%GetNodeToElements_(ans=n2e, tsize=indx(4), &
                                  globalNode=bndy_con(1), islocal=no)

    !INFO: loop over all elements connected to con(1)
    node_to_element_loop: DO jj = 1, indx(4)
      localCellNumber = cmesh%GetLocalElemNumber(globalElement=n2e(jj))

      CALL cmesh%FindEdge(globalElement=localCellNumber, &
                          edgeCon=bndy_con(1:indx(3)), &
                          isEdge=isok, islocal=yes, &
                          localEdgeNumber=localEdgeNumber, &
                          onlyBoundaryElement=onlyBoundaryElement)

      IF (isok) THEN
        obj%elemToEdge(1, ii) = localCellNumber
        obj%elemToEdge(2, ii) = localEdgeNumber
        EXIT node_to_element_loop
      END IF

    END DO node_to_element_loop

  END DO boundary_loop

  IF (ALLOCATED(n2e)) DEALLOCATE (n2e)
  IF (ALLOCATED(bndy_con)) DEALLOCATE (bndy_con)
  IF (ALLOCATED(cell_con)) DEALLOCATE (cell_con)
  IF (ALLOCATED(bndy2cell)) DEALLOCATE (bndy2cell)
  bmesh => NULL()
  cmesh => NULL()

  ! The edges of the boundary faces also hold DOFs
  CALL add_face_edges(obj)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE set_elem_to_edges

!----------------------------------------------------------------------------
!                                                             add_face_edges
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Add the edges of the boundary faces to elemToEdge in 3D
!
! A boundary face of a 3D cell has DOFs on its edges. This routine
! appends each edge of the faces in `elemToFace` to `elemToEdge`. An
! edge is added once, even if several faces, or the selected boundary
! curves, share it. Call it after `set_elem_to_faces`.
!
! @note
! The mesh must be linear: a face must have only its vertex nodes.
! Debug builds check that a face has at most four nodes.
! @endnote

SUBROUTINE add_face_edges(obj)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "add_face_edges()"
#endif

  LOGICAL(LGT), PARAMETER :: yes = .TRUE., no = .FALSE.
  INTEGER(I4B) :: ii, jj, tsize, nv, localCellNumber, localFaceNumber, &
                  localEdgeNumber, globalEdge, faceCon(TypeMeshOpt%maxCon)
  INTEGER(I4B), ALLOCATABLE :: newEdge(:, :)
  LOGICAL(LGT), ALLOCATABLE :: isAdded(:)
  LOGICAL(LGT) :: isok
  CLASS(AbstractMesh_), POINTER :: cmesh

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (obj%tElemToFace .EQ. 0) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  cmesh => obj%dom%GetMeshPointer(dim=3_I4B)
  ! It returns at once if the edges are numbered already
  CALL cmesh%InitiateEdgeConnectivity()

  ALLOCATE (isAdded(cmesh%GetTotalEdges()))
  isAdded = no

  ! A face has at most four edges
  tsize = obj%tElemToEdge
  ALLOCATE (newEdge(2, tsize + 4 * obj%tElemToFace))

  DO ii = 1, tsize
    newEdge(1:2, ii) = obj%elemToEdge(1:2, ii)
    globalEdge = cmesh%GetGlobalEdgeNumber( &
                 globalElement=newEdge(1, ii), &
                 localEdgeNumber=newEdge(2, ii), islocal=yes)
    isAdded(globalEdge) = yes
  END DO

  DO ii = 1, obj%tElemToFace
    localCellNumber = obj%elemToFace(1, ii)
    localFaceNumber = obj%elemToFace(2, ii)

    CALL cmesh%GetFacetConnectivity_( &
      globalElement=localCellNumber, iface=localFaceNumber, ans=faceCon, &
      tsize=nv, islocal=yes)

#ifdef DEBUG_VER
    isok = nv .LE. 4
    CALL AssertError1(isok, myName, &
                      "WIP: a face of a 3D cell should have at most 4 "// &
                      "nodes, but it has "//ToString(nv))
#endif

    ! The vertices of a face are in cyclic order
    DO jj = 1, nv
      CALL cmesh%FindEdge( &
        globalElement=localCellNumber, &
        edgeCon=[faceCon(jj), faceCon(MOD(jj, nv) + 1)], isEdge=isok, &
        localEdgeNumber=localEdgeNumber, onlyBoundaryElement=no, islocal=yes)

#ifdef DEBUG_VER
      CALL AssertError1(isok, myName, "an edge of a face is not found")
#endif

      globalEdge = cmesh%GetGlobalEdgeNumber( &
                   globalElement=localCellNumber, &
                   localEdgeNumber=localEdgeNumber, islocal=yes)

      IF (.NOT. isAdded(globalEdge)) THEN
        isAdded(globalEdge) = yes
        tsize = tsize + 1
        newEdge(1, tsize) = localCellNumber
        newEdge(2, tsize) = localEdgeNumber
      END IF
    END DO
  END DO

  CALL Reallocate(obj%elemToEdge, 2, tsize)
  obj%elemToEdge(1:2, 1:tsize) = newEdge(1:2, 1:tsize)
  obj%tElemToEdge = tsize

  DEALLOCATE (newEdge, isAdded)
  cmesh => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE add_face_edges

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
