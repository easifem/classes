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
!
!----------------------------------------------------------------------------

SUBROUTINE set_elem_to_faces(obj)
  CLASS(AbstractBC_), INTENT(INOUT) :: obj

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "set_elem_to_faces()"
#endif

  LOGICAL(LGT), PARAMETER :: onlyBoundaryElement = .TRUE., yes = .TRUE., &
                             no = .FALSE.

  ! INTEGER(I4B), PARAMETER :: expandFactor = 2

  INTEGER(I4B) :: ii, jj, nsd, tsize, indx(4), tmeshid, maxnode2elem, &
                  localFaceNumber, localCellNumber
  INTEGER(I4B), ALLOCATABLE :: intptr(:)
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
  tsize = nsd - 1
  intptr = obj%boundary%GetMeshID(dim=tsize)
  tmeshid = SIZE(intptr)
  ! The above statement tells us that this method works
  ! when isSelectionByMeshID is set to .true. in the boundary object

  isok = (tmeshid .EQ. 0) .OR. (nsd .LT. 2)

  IF (isok) THEN
    obj%tElemToFace = 0
    CALL Reallocate(obj%elemToFace, 0, 0)
    IF (ALLOCATED(intptr)) DEALLOCATE (intptr)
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

  ! here tsize = nsd - 1
  bmesh => obj%dom%GetMeshPointer(dim=tsize)

  indx = 0

  ! Here we are getting the total number of boundary elements
  ! which have meshid given in intptr
  indx(1) = bmesh%GetTotalElements(meshid=intptr(1:tmeshid))
  tsize = indx(1)
  ALLOCATE (bndy2cell(tsize))
  CALL Reallocate(obj%elemToFace, 2, tsize)
  obj%tElemToFace = tsize

  ! info: here we are getting the local element number of boundary
  CALL bmesh%GetElemNum_(meshid=intptr, islocal=yes, ans=bndy2cell, &
                         tsize=indx(2))

  tsize = cmesh%GetMaxNNE()

#ifdef DEBUG_VER
  isok = tsize .NE. 0
  CALL AssertError1(isok, myName, "maxNNE from mesh is zero")
#endif

  ALLOCATE (bndy_con(tsize), cell_con(tsize))

  ! info: Now we start a loop over all boundary elements
  !       here,tsize is total num of boundary elems returned by GetElemNum_
  tsize = indx(2)

  boundary_loop: DO ii = 1, tsize

    ! info: Here we are getting connectivity of boundary elements
    !       only vertex connectivity is needed
    !       here islocal is set to yes because globalElement is local
    CALL bmesh%GetConnectivity_(globalElement=bndy2cell(ii), &
                                ans=bndy_con, tsize=indx(3), &
                                islocal=yes, opt="V")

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
  IF (ALLOCATED(intptr)) DEALLOCATE (intptr)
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

  INTEGER(I4B) :: ii, jj, tsize, indx(4), tmeshid, maxnode2elem, &
                  localEdgeNumber, localCellNumber, nsd
  INTEGER(I4B), ALLOCATABLE  :: intptr(:)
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

  intptr = obj%boundary%GetMeshID(dim=dim)
  tmeshid = SIZE(intptr)

  isok = tmeshid .EQ. 0 .OR. (nsd .NE. 3)

  IF (isok) THEN
    obj%tElemToEdge = 0
    CALL Reallocate(obj%elemToEdge, 0, 0)
    ! In 3D the edges of the boundary faces also hold DOFs
    IF (nsd .EQ. 3) CALL add_face_edges(obj)
    IF (ALLOCATED(n2e)) DEALLOCATE (n2e)
    IF (ALLOCATED(bndy_con)) DEALLOCATE (bndy_con)
    IF (ALLOCATED(cell_con)) DEALLOCATE (cell_con)
    IF (ALLOCATED(bndy2cell)) DEALLOCATE (bndy2cell)
    IF (ALLOCATED(intptr)) DEALLOCATE (intptr)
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

  indx(1) = bmesh%GetTotalElements(meshid=intptr(1:tmeshid))
  tsize = indx(1)
  ALLOCATE (bndy2cell(tsize))
  CALL Reallocate(obj%elemToEdge, 2, tsize)
  obj%tElemToEdge = tsize

  ! INFO: here we are getting the local element number of boundary
  CALL bmesh%GetElemNum_(meshid=intptr, islocal=yes, ans=bndy2cell, &
                         tsize=indx(2))

  tsize = cmesh%GetMaxNNE()
  ALLOCATE (bndy_con(tsize), cell_con(tsize))

  ! INFO: A loop over all boundary elements, tsize is total num of bndy elem
  tsize = indx(2)
  boundary_loop: DO ii = 1, tsize

    CALL bmesh%GetConnectivity_(globalElement=bndy2cell(ii), &
                                ans=bndy_con, tsize=indx(3), &
                                islocal=yes, opt="V")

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
  IF (ALLOCATED(intptr)) DEALLOCATE (intptr)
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
