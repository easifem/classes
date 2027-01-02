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

SUBMODULE(AbstractMesh_Class) HDFMethods
USE ArangeUtility, ONLY: Arange
USE AssertUtility, ONLY: Assert
USE BaseType, ONLY: ReferenceElementInfo => TypeRefelemOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: EqualLine
USE Display_Method, ONLY: ToString
USE ElemData_Class, ONLY: ElemData_Set
USE ElemData_Class, ONLY: ElemData_Deallocate
USE GlobalData, ONLY: stdout
USE HDF5FileUtility, ONLY: HDF5GetEntities
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE HDF5FileUtility, ONLY: HDF5ReadVector
USE HDF5FileUtility, ONLY: HDF5ReadMatrix
USE InputUtility, ONLY: Input
USE NodeData_Class, ONLY: INTERNAL_NODE
USE NodeData_Class, ONLY: BOUNDARY_NODE
USE NodeData_Class, ONLY: NodeData_Set
USE NodeData_Class, ONLY: NodeData_SetNodeCoord
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: GetElementIndex
USE ReferenceElement_Method, ONLY: GetTotalNodes
USE StringUtility, ONLY: PathJoin
USE StringUtility, ONLY: PathDir
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractMesh_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif
LOGICAL(LGT) :: cases(3), isArg(3)
INTEGER(I4B), ALLOCATABLE :: entities0(:)
CHARACTER(:), ALLOCATABLE :: group0
INTEGER(I4B) :: tEntities

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

group0 = Input(option=group, DEFAULT="")

isArg = [PRESENT(group), PRESENT(DIM), PRESENT(entities)]

cases(1) = (.NOT. isArg(2)) .AND. (.NOT. isArg(3))
cases(2) = ALL(isArg(2:3))
cases(3) = isArg(2) .AND. (.NOT. isArg(3))

IF (cases(1)) THEN
  ! group present
  ! dim absent
  ! entities absent
  CALL MeshImportFromGroup(obj, hdf5, group0)

ELSE IF (cases(2)) THEN
  ! group present
  ! dim present
  ! entities present
  CALL MeshImportFromDim(obj, hdf5, group0, DIM, entities, SIZE(entities))

ELSE IF (cases(3)) THEN

  CALL HDF5GetEntities(hdf5=hdf5, group=group0, DIM=DIM, &
                       tEntities=tEntities)

  IF (tEntities .GT. 0_I4B) THEN
    entities0 = Arange(1_I4B, tEntities)
    CALL MeshImportFromDim(obj, hdf5, group0, DIM, entities0, tEntities)

  ELSE
#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'tEntities is zero')
#endif
  END IF

ELSE

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, "No case found.")
#endif

END IF

CALL obj%InitiateElementToElements()

IF (ALLOCATED(entities0)) DEALLOCATE (entities0)
group0 = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                           LocateNodeCoord
!----------------------------------------------------------------------------

FUNCTION LocateNodeCoord(hdf5, group, isok) RESULT(dsetname)
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  LOGICAL(LGT), INTENT(OUT) :: isok
  CHARACTER(:), ALLOCATABLE :: dsetname

  ! internal variables
  CHARACTER(:), ALLOCATABLE :: group0

  ! absolute path of group, so that PathDir gives its parent group
  group0 = PathJoin("/", group)

  ! group itself can be the nodeCoord dataset, but not a group
  dsetname = group0
  isok = hdf5%pathExists(dsetname)
  IF (isok) isok = .NOT. hdf5%IsGroup(dsetname)

  IF (.NOT. isok) THEN
    dsetname = PathJoin(group0, "nodeCoord")
    isok = hdf5%pathExists(dsetname)
  END IF

  IF (.NOT. isok) THEN
    ! nodeCoord in the parent group of group
    dsetname = PathJoin(PathDir(group0), "nodeCoord")
    isok = hdf5%pathExists(dsetname)
  END IF

END FUNCTION LocateNodeCoord

!----------------------------------------------------------------------------
!                                                              ReadNodeCoord
!----------------------------------------------------------------------------

! Read the dataset nodeCoord found by LocateNodeCoord.
!
! The columns of nodeCoord follow the order of the nodes in the mesh file.
! local_nptrs, stored next to nodeCoord, gives the column of each global
! node. If it is absent, column i belongs to the global node i.

SUBROUTINE ReadNodeCoord(hdf5, group, xij, nodeCol, isok)
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: xij(:, :)
  !! coordinates in the order of the file
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: nodeCol(:)
  !! nodeCol(g) is the column of the global node g in xij
  LOGICAL(LGT), INTENT(OUT) :: isok
  !! false if nodeCoord is not found, then nothing is read

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadNodeCoord()"
#endif
  CHARACTER(:), ALLOCATABLE :: dsetname
  LOGICAL(LGT) :: hasCol

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dsetname = LocateNodeCoord(hdf5, group, isok)

  IF (isok) THEN
    CALL hdf5%READ(dsetname, xij)

    dsetname = PathJoin(PathDir(dsetname), "local_nptrs")
    hasCol = hdf5%pathExists(dsetname)

    IF (hasCol) THEN
      CALL hdf5%READ(dsetname, nodeCol)
    ELSE
      nodeCol = Arange(1_I4B, SIZE(xij, 2))
    END IF
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadNodeCoord

!----------------------------------------------------------------------------
!                                                       SetNodeCoordFromFile
!----------------------------------------------------------------------------

! Read the coordinates from the file and store them in the node data.

SUBROUTINE SetNodeCoordFromFile(obj, hdf5, group)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetNodeCoordFromFile()"
#endif
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(3)
  INTEGER(I4B), ALLOCATABLE :: nodeCol(:)
  INTEGER(I4B) :: ii, jj, kk, tsize
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL ReadNodeCoord(hdf5=hdf5, group=group, xij=xij, nodeCol=nodeCol, &
                     isok=isok)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, 'cannot locate nodeCoord in path.')
#endif

  jj = SIZE(xij, 1)
  tsize = obj%GetTotalNodes()
  x = 0.0_DFP
  DO ii = 1, tsize
    kk = nodeCol(obj%GetGlobalNodeNumber(ii))
    x(1:jj) = xij(1:jj, kk)
    CALL NodeData_SetNodeCoord(obj%nodeData(ii)%ptr, x)
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE SetNodeCoordFromFile

!----------------------------------------------------------------------------
!                                                          SetElemTopologies
!----------------------------------------------------------------------------

! Set elemTopologies and tElemTopologies from tElements_topology_wise.

PURE SUBROUTINE SetElemTopologies(obj)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj

  INTEGER(I4B) :: ii

  obj%tElemTopologies = 0
  DO ii = 1, SIZE(obj%tElements_topology_wise)
    IF (obj%tElements_topology_wise(ii) .GT. 0) THEN
      obj%tElemTopologies = obj%tElemTopologies + 1
      obj%elemTopologies(obj%tElemTopologies) = &
        ReferenceElementInfo%elemTopologyName(ii)
    END IF
  END DO
END SUBROUTINE SetElemTopologies

!----------------------------------------------------------------------------
!                                                              GetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetNodeCoord1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetNodeCoord1()"
#endif
INTEGER(I4B) :: ii, jj
INTEGER(I4B), ALLOCATABLE :: nodeCol(:)
REAL(DFP), ALLOCATABLE :: xij(:, :)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(hdf5%IsOpen(), myName, "HDF5 file is not opened.")
#endif

#ifdef DEBUG_VER
CALL AssertError1(hdf5%IsRead(), myName, &
                  "HDF5 file does not have read access.")
#endif

CALL ReadNodeCoord(hdf5=hdf5, group=group, xij=xij, nodeCol=nodeCol, &
                   isok=isok)

#ifdef DEBUG_VER
CALL AssertError1(isok, myName, 'cannot locate nodeCoord in path')
#endif

! build nodeCoord
CALL Reallocate(nodeCoord, 3_I4B, obj%GetTotalNodes())
jj = SIZE(xij, 1)
DO ii = 1, SIZE(nodeCoord, 2)
  nodeCoord(1:jj, ii) = xij(1:jj, nodeCol(obj%GetGlobalNodeNumber(ii)))
END DO

IF (ALLOCATED(xij)) DEALLOCATE (xij)
IF (ALLOCATED(nodeCol)) DEALLOCATE (nodeCol)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetNodeCoord1

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseError(modName//"::"//myName//" - "// &
                  "[WIP]: This routine has not been implemented yet.")
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                         MeshImportScalar
!----------------------------------------------------------------------------

SUBROUTINE MeshImportScalar(obj, hdf5, group)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  CLASS(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  ! Define internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportScalar()"
#endif
  CHARACTER(:), ALLOCATABLE :: dsetname

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dsetname = TRIM(group)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%uid, group=dsetname, &
                      fieldname="uid", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%nsd, group=dsetname, &
                      fieldname="nsd", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%xidim, group=dsetname, &
                      fieldname="xidim", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%tElements, group=dsetname, &
                      fieldname="tElements", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%minX, group=dsetname, &
                      fieldname="minX", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%minY, group=dsetname, &
                      fieldname="minY", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%minZ, group=dsetname, &
                      fieldname="minZ", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%maxX, group=dsetname, &
                      fieldname="maxX", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%maxY, group=dsetname, &
                      fieldname="maxY", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%maxZ, group=dsetname, &
                      fieldname="maxZ", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%x, group=dsetname, &
                      fieldname="x", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%y, group=dsetname, &
                      fieldname="y", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=obj%z, group=dsetname, &
                      fieldname="z", check=.TRUE.)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportScalar

!----------------------------------------------------------------------------
!                                                          MeshImportVector
!----------------------------------------------------------------------------

SUBROUTINE MeshImportVector(obj, hdf5, group, connectivity, elemNumber, &
                            internalNptrs)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  CLASS(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: connectivity(:, :)
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: elemNumber(:)
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT), OPTIONAL :: internalNptrs(:)

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportVector()"
#endif
  CHARACTER(:), ALLOCATABLE :: dsetname
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dsetname = TRIM(group)

  CALL HDF5ReadVector(hdf5=hdf5, VALUE=obj%boundingEntity, group=dsetname, &
                      fieldname="boundingEntity", check=.FALSE.)

  ! If boundingEntity is not initiated then we initiate it with size=0
  ! Bounding entity will not be initiated for point type
  IF (.NOT. ALLOCATED(obj%boundingEntity)) THEN
    CALL Reallocate(obj%boundingEntity, 0)
  END IF

  CALL HDF5ReadVector(hdf5=hdf5, VALUE=elemNumber, group=dsetname, &
                      fieldname="elemNumber", check=.TRUE.)

  isok = .FALSE.
  IF (ALLOCATED(elemNumber)) THEN
    isok = SIZE(elemNumber) .NE. 0
  END IF

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, &
                    "either elemNumber not allocated or size of "// &
                    "elemNumber is zero")
#endif

  CALL HDF5ReadMatrix(hdf5=hdf5, VALUE=connectivity, group=dsetname, &
                      fieldname="connectivity", check=.TRUE.)

  isok = ALLOCATED(connectivity)
  IF (isok) THEN
    isok = SIZE(connectivity, 1) .NE. 0 .AND. SIZE(connectivity, 2) .NE. 0
  END IF

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, &
                    'either connectivity not allocated, or its size is zero')
#endif

  obj%maxNNE = SIZE(connectivity, 1)

  IF (PRESENT(internalNptrs)) THEN
    CALL HDF5ReadVector(hdf5=hdf5, VALUE=internalNptrs, group=dsetname, &
                        fieldname="intNodeNumber", check=.TRUE.)
  END IF

  obj%maxElemNum = MAXVAL(elemNumber)
  obj%minElemNum = MINVAL(elemNumber)
  obj%maxNptrs = MAXVAL(connectivity)
  obj%minNptrs = MINVAL(connectivity)

  dsetname = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportVector

!----------------------------------------------------------------------------
!                                                     MeshImportCheckError
!----------------------------------------------------------------------------

SUBROUTINE MeshImportCheckError(hdf5, group)
  CLASS(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group

! Define internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportCheckError()"
#endif
  CHARACTER(:), ALLOCATABLE :: dsetname
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dsetname = TRIM(group)

#ifdef DEBUG_VER
  isok = hdf5%IsOpen()
  CALL AssertError1(isok, myName, "file not opened.")
#endif

#ifdef DEBUG_VER
  isok = hdf5%IsRead()
  CALL AssertError1(isok, myName, "file does not have read access.")
#endif

  isok = hdf5%isGroup(dsetname)
#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, &
                    dsetname//' is not a group; it should be a group which '// &
                    'contains the meshEntity')
#endif

  isok = hdf5%PathExists(dsetname)

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, &
                    dsetname//' path does not exists')
#endif

  dsetname = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportCheckError

!----------------------------------------------------------------------------
!                                                   MeshImportElementData
!----------------------------------------------------------------------------

SUBROUTINE MeshImportElementData(obj, hdf5, group, connectivity, elemNumber)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  CLASS(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  INTEGER(I4B), INTENT(IN) :: connectivity(:, :)
  INTEGER(I4B), INTENT(IN) :: elemNumber(:)

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportElementData()"
#endif
  INTEGER(I4B) :: ii, elemType, meshID, topo
  CHARACTER(:), ALLOCATABLE :: dsetname

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dsetname = TRIM(group)

  ALLOCATE (obj%elementData(obj%tElements))

  CALL Reallocate(obj%local_elemNumber, obj%maxElemNum)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=elemType, group=dsetname, &
                      fieldname="elemType", check=.TRUE.)

  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=meshID, group=dsetname, &
                      fieldname="uid", check=.TRUE.)

  topo = GetElementIndex(elemType)
  obj%tElements_topology_wise(topo) = obj%tElements
  CALL SetElemTopologies(obj)

!$OMP PARALLEL DO PRIVATE(ii)
  DO ii = 1, obj%tElements
    obj%local_elemNumber(elemNumber(ii)) = ii

    ALLOCATE (obj%elementData(ii)%ptr)
    CALL ElemData_Deallocate(obj%elementData(ii)%ptr)

    CALL ElemData_Set(obj=obj%elementData(ii)%ptr, &
                      globalElemNum=elemNumber(ii), &
                      localElemNum=ii, &
                      globalNodes=connectivity(:, ii), &
                      NAME=elemType, &
                      isActive=.TRUE., &
                      meshID=meshID)
  END DO
!$OMP END PARALLEL DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportElementData

!----------------------------------------------------------------------------
!                                                   MeshImportElementData
!----------------------------------------------------------------------------

SUBROUTINE MeshImportElementDataFromDim(obj, elemType, meshID, connectivity, &
                                        elemNumber, istart, iend, nne)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: elemType
  INTEGER(I4B), INTENT(IN) :: meshID
  INTEGER(I4B), INTENT(IN) :: connectivity(:, :)
  INTEGER(I4B), INTENT(IN) :: elemNumber(:)
  INTEGER(I4B), INTENT(IN) :: istart
  INTEGER(I4B), INTENT(IN) :: iend
  INTEGER(I4B), INTENT(IN) :: nne

  ! Internal variables
  INTEGER(I4B) :: ii
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportElementDataFromDim()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

!$OMP PARALLEL DO PRIVATE(ii)
  DO ii = istart, iend
    obj%local_elemNumber(elemNumber(ii)) = ii

    ALLOCATE (obj%elementData(ii)%ptr)
    CALL ElemData_Deallocate(obj%elementData(ii)%ptr)

    CALL ElemData_Set(obj=obj%elementData(ii)%ptr, &
                      globalElemNum=elemNumber(ii), &
                      localElemNum=ii, &
                      globalNodes=connectivity(1:nne, ii), &
                      NAME=elemType, &
                      isActive=.TRUE., &
                      meshID=meshID)

  END DO
!$OMP END PARALLEL DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE MeshImportElementDataFromDim

!----------------------------------------------------------------------------
!                                                   MeshImportNodeData
!----------------------------------------------------------------------------

SUBROUTINE MeshImportNodeData(obj, connectivity, internalNptrs)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: connectivity(:, :)
  INTEGER(I4B), INTENT(IN) :: internalNptrs(:)

  ! Internal veriables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportNodeData()"
#endif
  INTEGER(I4B) :: ii, jj, aint, dummy
  LOGICAL(LGT), ALLOCATABLE :: mask(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  aint = SIZE(connectivity, 1)
  CALL Reallocate(obj%local_nptrs, obj%maxNptrs)

  DO CONCURRENT(ii=1:obj%tElements)
    DO jj = 1, aint
      obj%local_nptrs(connectivity(jj, ii)) = connectivity(jj, ii)
    END DO
  END DO

  obj%tNodes = COUNT(obj%local_nptrs .NE. 0)
  ALLOCATE (obj%nodeData(obj%tNodes))
  CALL Reallocate(mask, obj%maxNptrs)
  mask = .FALSE.
  mask(internalNptrs) = .TRUE.

  dummy = 0
  loop1: DO ii = 1, obj%maxNptrs
    IF (obj%local_nptrs(ii) .EQ. 0) CYCLE loop1

    dummy = dummy + 1

    IF (mask(ii)) THEN
      aint = INTERNAL_NODE
    ELSE
      aint = BOUNDARY_NODE
    END IF

    ALLOCATE (obj%nodeData(dummy)%ptr)

    CALL NodeData_Set(obj=obj%nodeData(dummy)%ptr, &
                      globalNodeNum=obj%local_nptrs(ii), &
                      localNodeNum=dummy, &
                      nodeType=aint)

    obj%local_nptrs(ii) = dummy
  END DO loop1

  IF (ALLOCATED(mask)) DEALLOCATE (mask)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE MeshImportNodeData

!----------------------------------------------------------------------------
!                                                        MeshImportNodeData
!----------------------------------------------------------------------------

SUBROUTINE MeshImportNodeDataFromDim(obj, connectivity)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: connectivity(:, :)

  ! Internal veriables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportNodeDataFromDim()"
#endif
  INTEGER(I4B) :: ii, jj, aint, dummy
  LOGICAL(LGT) :: problem, isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  aint = SIZE(connectivity, 1)
  CALL Reallocate(obj%local_nptrs, obj%maxNptrs)

  DO ii = 1, obj%tElements
    DO jj = 1, aint
      dummy = connectivity(jj, ii)
      IF (dummy .NE. 0) THEN
        obj%local_nptrs(dummy) = dummy
      END IF
    END DO
  END DO

  obj%tNodes = COUNT(obj%local_nptrs .NE. 0)
  ALLOCATE (obj%nodeData(obj%tNodes))

  dummy = 0
  loop1: DO ii = 1, obj%maxNptrs
    IF (obj%local_nptrs(ii) .EQ. 0) CYCLE loop1

    dummy = dummy + 1

#ifdef DEBUG_VER
    isok = .NOT. ASSOCIATED(obj%nodeData(dummy)%ptr)
    CALL AssertError1(isok, myName, &
                      'obj%nodeData('//ToString(dummy)// &
                      ')%ptr is already associated')
#endif

    ALLOCATE (obj%nodeData(dummy)%ptr)

    CALL NodeData_Set(obj=obj%nodeData(dummy)%ptr, &
                      globalNodeNum=obj%local_nptrs(ii), &
                      localNodeNum=dummy, &
                      nodeType=INTERNAL_NODE)

    obj%local_nptrs(ii) = dummy
  END DO loop1

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportNodeDataFromDim

!----------------------------------------------------------------------------
!                                                   MeshImportFromGroup
!----------------------------------------------------------------------------

SUBROUTINE MeshImportFromGroup(obj, hdf5, group)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  CLASS(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportFromGroup()"
#endif
  INTEGER(I4B), ALLOCATABLE :: connectivity(:, :), elemNumber(:), &
                               internalNptrs(:)
  TYPE(CPUTime_) :: TypeCPUTime

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL obj%DEALLOCATE()

  CALL MeshImportCheckError(hdf5, group)

  IF (obj%showTime) THEN
    CALL Display("Showing Time States of Importing Mesh", unitno=stdout)
    CALL EqualLine(unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF

  CALL MeshImportScalar(obj, hdf5, group)

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing scalar data [MeshImportScalar] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  CALL MeshImportVector(obj, hdf5, group, connectivity, elemNumber, &
                        internalNptrs)

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing vector data [MeshImportVector] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  CALL MeshImportElementData(obj, hdf5, group, connectivity, elemNumber)

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing element data "// &
                 "[MeshImportElementData] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  CALL MeshImportNodeData(obj, connectivity, internalNptrs)

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing node data [MeshImportNodeData] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  CALL SetNodeCoordFromFile(obj=obj, hdf5=hdf5, group=group)

  IF (ALLOCATED(elemNumber)) DEALLOCATE (elemNumber)
  IF (ALLOCATED(connectivity)) DEALLOCATE (connectivity)
  IF (ALLOCATED(internalNptrs)) DEALLOCATE (internalNptrs)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportFromGroup

!----------------------------------------------------------------------------
!                                                       MeshImportFromDim
!----------------------------------------------------------------------------

SUBROUTINE MeshImportFromDim(obj, hdf5, group, dim, entities, tEntities)
  CLASS(AbstractMesh_), INTENT(INOUT) :: obj
  CLASS(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  INTEGER(I4B), INTENT(IN) :: dim
  INTEGER(I4B), INTENT(IN) :: entities(:)
  INTEGER(I4B), INTENT(IN) :: tEntities

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MeshImportFromDim()"
#endif
  INTEGER(I4B), ALLOCATABLE :: connectivity(:, :), elemNumber(:), &
                               temp_int_2d(:, :), temp_int_1d(:), &
                               boundingEntity(:), tBounds(:), allBounds(:)
  INTEGER(I4B) :: ii, jj, kk, tElements(tEntities), &
                  nsd(tEntities), uid(tEntities), elemType(tEntities), &
                  nne(tEntities), aint, bint, maxBoundingEntities, &
                  xidim(tEntities)
  CHARACTER(:), ALLOCATABLE :: dsetname, prefix
  REAL(DFP), DIMENSION(3, tEntities) :: min_xyz, max_xyz
  TYPE(CPUTime_) :: TypeCPUTime
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')

#endif

  CALL obj%DEALLOCATE()

  IF (obj%showTime) THEN
    CALL Display("Showing Time States of Importing Mesh", unitno=stdout)
    CALL EqualLine(unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF

  SELECT CASE (dim)
  CASE (0_I4B)
    prefix = group//"/pointEntities_"
  CASE (1_I4B)
    prefix = group//"/curveEntities_"
  CASE (2_I4B)
    prefix = group//"/surfaceEntities_"
  CASE (3_I4B)
    prefix = group//"/volumeEntities_"
  CASE DEFAULT
#ifdef DEBUG_VER
    CALL AssertError1(math%no, myName, "No case found for dim")
#endif
  END SELECT

  DO ii = 1, tEntities
    dsetname = prefix//ToString(entities(ii))
    CALL MeshImportCheckError(hdf5, dsetname)
    CALL MeshImportScalar(obj, hdf5, dsetname)
    CALL HDF5ReadScalar(hdf5=hdf5, VALUE=elemType(ii), group=dsetname, &
                        fieldname="elemType", check=.TRUE.)

    nne(ii) = GetTotalNodes(elemType(ii))

    uid(ii) = obj%uid
    nsd(ii) = obj%nsd
    xidim(ii) = obj%xidim
    tElements(ii) = obj%tElements
    min_xyz(1, ii) = obj%minX
    min_xyz(2, ii) = obj%minY
    min_xyz(3, ii) = obj%minZ
    max_xyz(1, ii) = obj%maxX
    max_xyz(2, ii) = obj%maxY
    max_xyz(3, ii) = obj%maxZ

    ! the file gives no box for a point entity, only the point
    IF (dim .EQ. 0) THEN
      min_xyz(1:3, ii) = [obj%x, obj%y, obj%z]
      max_xyz(1:3, ii) = min_xyz(1:3, ii)
    END IF

    aint = GetElementIndex(elemType(ii))
    obj%tElements_topology_wise(aint) = obj%tElements_topology_wise(aint) &
                                        + tElements(ii)

  END DO

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing scalar data [MeshImportScalar] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

#ifdef DEBUG_VER
  CALL Assert(nn=nsd, &
              msg= &
              "[INTERNAL ERROR] :: nsd of all entities is not the same.", &
              FILE=__FILE__, line=__LINE__, routine=myName)

  CALL Assert(nn=xidim, &
              msg="[INTERNAL ERROR] :: xidim of all entities is not the "// &
              "same.", FILE=__FILE__, line=__LINE__, routine=myName)
#endif

  CALL SetElemTopologies(obj)

  ! the bounding box of all entities
  obj%minX = MINVAL(min_xyz(1, :))
  obj%minY = MINVAL(min_xyz(2, :))
  obj%minZ = MINVAL(min_xyz(3, :))
  obj%maxX = MAXVAL(max_xyz(1, :))
  obj%maxY = MAXVAL(max_xyz(2, :))
  obj%maxZ = MAXVAL(max_xyz(3, :))

  obj%maxNNE = MAXVAL(nne)
  obj%tElements = SUM(tElements)

  isok = obj%maxNNE .NE. 0 .AND. obj%tElements .NE. 0

#ifdef DEBUG_VER
  CALL AssertError1(isok, myName, "maxNNE or tElements are zero.")
#endif

  CALL Reallocate(connectivity, obj%maxNNE, obj%tElements)
  CALL Reallocate(elemNumber, obj%tElements)

  ALLOCATE (allBounds(0))

  aint = 0
  bint = 0
  DO ii = 1, tEntities
    dsetname = prefix//ToString(entities(ii))
    CALL MeshImportVector(obj, hdf5, dsetname, temp_int_2d, temp_int_1d)
    aint = bint + 1
    bint = bint + tElements(ii)
    connectivity(1:nne(ii), aint:bint) = &
      temp_int_2d(1:nne(ii), 1:tElements(ii))
    elemNumber(aint:bint) = temp_int_1d(1:tElements(ii))

    ! an empty array in the constructor makes gfortran call realloc with
    ! size 0, so no part of it is empty (#1995); a point has no bounding
    ! entities
    IF (SIZE(obj%boundingEntity) .GT. 0) THEN
      IF (SIZE(allBounds) .EQ. 0) THEN
        allBounds = obj%boundingEntity
      ELSE
        allBounds = [allBounds, obj%boundingEntity]
      END IF
    END IF
  END DO

  ! the entity numbers can have gaps, so the largest one gives the size
  maxBoundingEntities = MAX(0_I4B, MAXVAL(ABS(allBounds)))
  CALL Reallocate(boundingEntity, maxBoundingEntities)
  CALL Reallocate(tBounds, maxBoundingEntities)

  DO jj = 1, SIZE(allBounds)
    kk = ABS(allBounds(jj))
    boundingEntity(kk) = allBounds(jj)
    tBounds(kk) = tBounds(kk) + 1
  END DO

  ! an entity used more than once lies inside the mesh, so it is left out
  aint = COUNT(tBounds .EQ. 1)
  CALL Reallocate(obj%boundingEntity, aint)
  obj%boundingEntity(1:aint) = PACK(boundingEntity, tBounds .EQ. 1)

  obj%maxElemNum = MAXVAL(elemNumber)
  obj%minElemNum = MINVAL(elemNumber)
  obj%maxNptrs = MAXVAL(connectivity)
  obj%minNptrs = MINVAL(connectivity)

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing vector data [MeshImportVector] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  ALLOCATE (obj%elementData(obj%tElements))

  CALL Reallocate(obj%local_elemNumber, obj%maxElemNum)

  bint = 0
  DO ii = 1, tEntities
    aint = bint + 1
    bint = bint + tElements(ii)
    CALL MeshImportElementDataFromDim(obj=obj, elemType=elemType(ii), &
                                      meshID=entities(ii), &
                                      connectivity=connectivity, &
                                      elemNumber=elemNumber, &
                                      istart=aint, &
                                      iend=bint, &
                                      nne=nne(ii))
  END DO

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing element data "// &
                 "[MeshImportElementData] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  CALL MeshImportNodeDataFromDim(obj, connectivity)

#ifdef DEBUG_VER
  IF (obj%showTime) THEN
    CALL TypeCPUTime%SetEndTime()
    CALL Display(modName//" : "//myName// &
                 " : time in importing node data [MeshImportNodeData] : "// &
                 ToString(TypeCPUTime%GetTime()), unitno=stdout)
    CALL TypeCPUTime%SetStartTime()
  END IF
#endif

  CALL SetNodeCoordFromFile(obj=obj, hdf5=hdf5, group=group)

  IF (ALLOCATED(connectivity)) DEALLOCATE (connectivity)
  IF (ALLOCATED(elemNumber)) DEALLOCATE (elemNumber)
  IF (ALLOCATED(temp_int_2d)) DEALLOCATE (temp_int_2d)
  IF (ALLOCATED(temp_int_1d)) DEALLOCATE (temp_int_1d)
  IF (ALLOCATED(boundingEntity)) DEALLOCATE (boundingEntity)
  IF (ALLOCATED(tBounds)) DEALLOCATE (tBounds)
  IF (ALLOCATED(allBounds)) DEALLOCATE (allBounds)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MeshImportFromDim

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
