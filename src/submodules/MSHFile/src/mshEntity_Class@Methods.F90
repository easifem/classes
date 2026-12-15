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

SUBMODULE(mshEntity_Class) Methods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_Final
CALL obj%DEALLOCATE()
END PROCEDURE ent_Final

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_Deallocate
obj%uid = 0
obj%xiDim = 0
obj%elemType = 0
obj%minX = 0.0
obj%minY = 0.0
obj%minZ = 0.0
obj%maxX = 0.0
obj%maxY = 0.0
obj%maxZ = 0.0
obj%x = 0.0
obj%y = 0.0
obj%z = 0.0
IF (ALLOCATED(obj%physicalTag)) DEALLOCATE (obj%physicalTag)
IF (ALLOCATED(obj%IntNodeNumber)) DEALLOCATE (obj%IntNodeNumber)
IF (ALLOCATED(obj%ElemNumber)) DEALLOCATE (obj%ElemNumber)
IF (ALLOCATED(obj%Connectivity)) DEALLOCATE (obj%Connectivity)
IF (ALLOCATED(obj%BoundingEntity)) DEALLOCATE (obj%BoundingEntity)
IF (ALLOCATED(obj%NodeCoord)) DEALLOCATE (obj%NodeCoord)
END PROCEDURE ent_Deallocate

!----------------------------------------------------------------------------
!                                                               gotoEntities
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_GotoTag
! Define internal variables
INTEGER(I4B) :: IOSTAT, unitNo, icr
CHARACTER(100) :: Dummy, IOMSG
CHARACTER(*), PARAMETER :: myName = "ent_GotoTag"
LOGICAL(LGT) :: isNotOpen, isNotRead, isNotInit

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] GotoTag()')
#endif

isNotOpen = .NOT. mshFile%isOpen()
isNotRead = .NOT. mshFile%isRead()
isNotInit = .NOT. mshFile%isInitiated()

IF (isNotOpen .OR. isNotRead .OR. isNotInit) THEN
  CALL e%raiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: mshFile is either not opened or '// &
                    'does not have read access!')
  error = -1
  RETURN
END IF

error = 0
unitNo = mshFile%getUnitNo()

! Read the file once from the start: the first end of file means that
! the tag is missing
CALL mshFile%REWIND()

readLoop: DO
  Dummy = ""
  IOMSG = ""
  READ (unitNo, "(A)", IOSTAT=IOSTAT, IOMSG=IOMSG) Dummy

  IF (IS_IOSTAT_END(IOSTAT)) CALL mshFile%setEOFStat(.TRUE.)

  IF (IOSTAT .NE. 0) THEN
    error = -2
    CALL e%raiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Could not find $Entities !'// &
                      ' :: IOSTAT='//TOSTRING(IOSTAT)// &
                      ' :: IOMSG='//TRIM(IOMSG))
    EXIT readLoop
  END IF

  ! Remove the carriage return of a file with CRLF line ends
  icr = INDEX(Dummy, ACHAR(13))
  IF (icr .GT. 0) Dummy(icr:) = " "

  IF (TRIM(ADJUSTL(Dummy)) .EQ. '$Entities') EXIT readLoop
END DO readLoop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[END] GotoTag()')
#endif
END PROCEDURE ent_GotoTag

!----------------------------------------------------------------------------
!                                                           Write
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_Write
CHARACTER(*), PARAMETER :: myName = "ent_Write()"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] Write()')
#endif

SELECT CASE (dim)
CASE (0)
  CALL WritePointEntity(obj, afile)
CASE (1)
  CALL WriteCurveEntity(obj, afile)
CASE (2)
  CALL WriteSurfaceEntity(obj, afile)
CASE (3)
  CALL WriteVolumeEntity(obj, afile)
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] Write()')
#endif
END PROCEDURE ent_Write

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE WritePointEntity(obj, afile)
  CLASS(mshEntity_), INTENT(IN) :: obj
  CLASS(TxtFile_), INTENT(INOUT) :: afile

  ! Define internal variables
  INTEGER(I4B) :: unitNo
  INTEGER(I4B) :: ii
  INTEGER(I4B) :: numPhysicalTags
  TYPE(String) :: astr

  astr = tostring(obj%uid)//" " &
         //tostring(obj%x)//" " &
         //tostring(obj%y)//" " &
         //tostring(obj%z)

  IF (ALLOCATED(obj%physicalTag)) THEN
    numPhysicalTags = SIZE(obj%physicalTag)
    astr = astr//" "//tostring(numPhysicalTags)//" "
    DO ii = 1, numPhysicalTags
      astr = astr//" "// &
        & tostring(obj%physicalTag(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  unitNo = afile%getUnitNo()

  WRITE (unitNo, "(A)") astr%chars()

END SUBROUTINE WritePointEntity

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE WriteCurveEntity(obj, afile)
  CLASS(mshEntity_), INTENT(IN) :: obj
  CLASS(TxtFile_), INTENT(INOUT) :: afile

  ! Define internal variables
  INTEGER(I4B) :: unitNo
  INTEGER(I4B) :: ii
  INTEGER(I4B) :: n
  TYPE(String) :: astr

  astr = tostring(obj%uid)//" " &
         //tostring(obj%minx)//" " &
         //tostring(obj%miny)//" " &
         //tostring(obj%minz)//" " &
         //tostring(obj%maxx)//" " &
         //tostring(obj%maxy)//" " &
         //tostring(obj%maxz)

  IF (ALLOCATED(obj%physicalTag)) THEN
    n = SIZE(obj%physicalTag)
    astr = astr//" "//tostring(n)//" "
    DO ii = 1, n
      astr = astr//" "// &
        & tostring(obj%physicalTag(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  IF (ALLOCATED(obj%boundingEntity)) THEN
    n = SIZE(obj%boundingEntity)
    astr = astr//" "//tostring(n)
    DO ii = 1, n
      astr = astr//" "// &
        & tostring(obj%boundingEntity(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  unitNo = afile%getUnitNo()

  WRITE (unitNo, "(A)") astr%chars()

END SUBROUTINE WriteCurveEntity

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE WriteSurfaceEntity(obj, afile)
  CLASS(mshEntity_), INTENT(IN) :: obj
  CLASS(TxtFile_), INTENT(INOUT) :: afile

  ! Define internal variables
  INTEGER(I4B) :: unitNo
  INTEGER(I4B) :: ii
  INTEGER(I4B) :: n
  TYPE(String) :: astr

  astr = tostring(obj%uid)//" " &
         //tostring(obj%minx)//" " &
         //tostring(obj%miny)//" " &
         //tostring(obj%minz)//" " &
         //tostring(obj%maxx)//" " &
         //tostring(obj%maxy)//" " &
         //tostring(obj%maxz)

  IF (ALLOCATED(obj%physicalTag)) THEN
    n = SIZE(obj%physicalTag)
    astr = astr//" "//tostring(n)//" "
    DO ii = 1, n
      astr = astr//" "// &
        & tostring(obj%physicalTag(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  IF (ALLOCATED(obj%boundingEntity)) THEN
    n = SIZE(obj%boundingEntity)
    astr = astr//" "//tostring(n)
    DO ii = 1, n
      astr = astr//" "// &
        & tostring(obj%boundingEntity(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  unitNo = afile%getUnitNo()

  WRITE (unitNo, "(A)") astr%chars()

END SUBROUTINE WriteSurfaceEntity

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE WriteVolumeEntity(obj, afile)
  CLASS(mshEntity_), INTENT(IN) :: obj
  CLASS(TxtFile_), INTENT(INOUT) :: afile

  ! Define internal variables
  INTEGER(I4B) :: unitNo
  INTEGER(I4B) :: ii
  INTEGER(I4B) :: n
  TYPE(String) :: astr

  astr = tostring(obj%uid)//" " &
         //tostring(obj%minx)//" " &
         //tostring(obj%miny)//" " &
         //tostring(obj%minz)//" " &
         //tostring(obj%maxx)//" " &
         //tostring(obj%maxy)//" " &
         //tostring(obj%maxz)

  IF (ALLOCATED(obj%physicalTag)) THEN
    n = SIZE(obj%physicalTag)
    astr = astr//" "//tostring(n)//" "
    DO ii = 1, n
      astr = astr//" "// &
        & tostring(obj%physicalTag(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  IF (ALLOCATED(obj%boundingEntity)) THEN
    n = SIZE(obj%boundingEntity)
    astr = astr//" "//tostring(n)
    DO ii = 1, n
      astr = astr//" "// &
        & tostring(obj%boundingEntity(ii))
    END DO
  ELSE
    astr = astr//" 0"
  END IF

  unitNo = afile%getUnitNo()

  WRITE (unitNo, "(A)") astr%chars()

END SUBROUTINE WriteVolumeEntity

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_WriteNodeBlock
TYPE(String) :: astr
INTEGER(I4B) :: unitNo
INTEGER(I4B) :: n
INTEGER(I4B) :: jj

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ent_WriteNodeBlock()"
LOGICAL(LGT) :: isok
#endif

unitNo = afile%getUnitNo()
astr = tostring(obj%xidim)//" "// &
       tostring(obj%uid)//" "//"0 "

IF (ALLOCATED(obj%intNodeNumber)) THEN
  n = SIZE(obj%intNodeNumber)
  astr = astr//tostring(n)
ELSE
  astr = astr//"0 "
  n = 0
END IF

#ifdef DEBUG_VER
IF (n .GT. 0) THEN
  isok = ALLOCATED(obj%NodeCoord)
  IF (isok) isok = SIZE(obj%NodeCoord, 1) .EQ. 3 .AND. &
                   SIZE(obj%NodeCoord, 2) .GE. n
  IF (.NOT. isok) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: NodeCoord should have 3 rows'// &
                      ' and one column per node')
  END IF
END IF
#endif

WRITE (unitNo, "(A)") astr%chars()

astr = ""

DO jj = 1, n
  WRITE (unitNo, "(A)") tostring(obj%intNodeNumber(jj))
END DO

DO jj = 1, n
  WRITE (unitNo, "(A)") &
    & str(obj%NodeCoord(1, jj))//" "// &
    & str(obj%NodeCoord(2, jj))//" "// &
    & str(obj%NodeCoord(3, jj))
END DO

END PROCEDURE ent_WriteNodeBlock

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_WriteElementBlock
TYPE(String) :: astr
INTEGER(I4B) :: unitNo
INTEGER(I4B) :: n
INTEGER(I4B) :: jj
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ent_WriteElementBlock()"
LOGICAL(LGT) :: isok
#endif

IF (ALLOCATED(obj%ElemNumber)) THEN
  n = SIZE(obj%elemNumber)
  IF (n .GT. 0) THEN

#ifdef DEBUG_VER
    isok = ALLOCATED(obj%Connectivity)
    IF (isok) isok = SIZE(obj%Connectivity, 2) .GE. n
    IF (.NOT. isok) THEN
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[INTERNAL ERROR] :: Connectivity should have'// &
                        ' one column per element')
    END IF
#endif

    unitNo = afile%getUnitNo()
    astr = tostring(obj%xidim)//" "// &
           tostring(obj%uid)//" "// &
           tostring(obj%elemType)//" "//tostring(n)

    WRITE (unitNo, "(A)") astr%chars()

    DO jj = 1, n
      astr = tostring(obj%elemNumber(jj))
      DO ii = 1, SIZE(obj%Connectivity, 1)
        astr = astr//" "//tostring(obj%Connectivity(ii, jj))
      END DO
      WRITE (unitNo, "(A)") astr%chars()
    END DO
  END IF
END IF

END PROCEDURE ent_WriteElementBlock

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_display
CALL Display(Msg, UnitNo=UnitNo)
CALL Display(obj%UiD, Msg="Tag: ", unitNo=unitNo)
SELECT CASE (obj%XiDim)
CASE (0)
  CALL Display("Type: Point", unitNo=unitNo)
  CALL Display(obj%X, "X: ", unitNo=unitNo)
  CALL Display(obj%Y, "Y: ", unitNo=unitNo)
  CALL Display(obj%Z, "Z: ", unitNo=unitNo)
CASE (1)
  CALL Display("Type: Curve", unitNo=unitNo)
  CALL Display(obj%minX, "minX: ", unitNo=unitNo)
  CALL Display(obj%minY, "minY: ", unitNo=unitNo)
  CALL Display(obj%minZ, "minZ: ", unitNo=unitNo)
  CALL Display(obj%maxX, "maxX: ", unitNo=unitNo)
  CALL Display(obj%maxY, "maxY: ", unitNo=unitNo)
  CALL Display(obj%maxZ, "maxZ: ", unitNo=unitNo)
  IF (ALLOCATED(obj%BoundingEntity)) THEN
    CALL Display(obj%BoundingEntity, "Bounding points: ", unitNo=unitNo)
  END IF
CASE (2)
  CALL Display("Type: Surface", unitNo=unitNo)
  CALL Display(obj%minX, "minX: ", unitNo=unitNo)
  CALL Display(obj%minY, "minY: ", unitNo=unitNo)
  CALL Display(obj%minZ, "minZ: ", unitNo=unitNo)
  CALL Display(obj%maxX, "maxX: ", unitNo=unitNo)
  CALL Display(obj%maxY, "maxY: ", unitNo=unitNo)
  CALL Display(obj%maxZ, "maxZ: ", unitNo=unitNo)
  IF (ALLOCATED(obj%BoundingEntity)) THEN
    CALL Display(obj%BoundingEntity, "Bounding curves: ", unitNo=unitNo)
  END IF
CASE (3)
  CALL Display("Type: Volume", unitNo=unitNo)
  CALL Display(obj%minX, "minX: ", unitNo=unitNo)
  CALL Display(obj%minY, "minY: ", unitNo=unitNo)
  CALL Display(obj%minZ, "minZ: ", unitNo=unitNo)
  CALL Display(obj%maxX, "maxX: ", unitNo=unitNo)
  CALL Display(obj%maxY, "maxY: ", unitNo=unitNo)
  CALL Display(obj%maxZ, "maxZ: ", unitNo=unitNo)
  IF (ALLOCATED(obj%BoundingEntity)) THEN
    CALL Display(obj%BoundingEntity, "Bounding surfaces: ", unitNo=unitNo)
  END IF
END SELECT
! Physical Tag
IF (ALLOCATED(obj%physicalTag)) THEN
  CALL Display(obj%physicalTag, "physicalTag: ", unitNo=unitNo)
END IF
! Nodes
IF (ALLOCATED(obj%IntNodeNumber)) THEN
  CALL Display(obj%IntNodeNumber, "Internal Node Number: ", unitNo=unitNo)
END IF
IF (ALLOCATED(obj%NodeCoord)) THEN
  CALL Display(TRANSPOSE(obj%NodeCoord), "Nodal Coordinates: ", &
    & unitNo=unitNo)
END IF
! Elements
IF (ALLOCATED(obj%ElemNumber)) THEN
  CALL Display(obj%ElemNumber, "Element number: ", unitNo=unitNo)
END IF
IF (ALLOCATED(obj%Connectivity)) THEN
  CALL Display(TRANSPOSE(obj%Connectivity), "Connectivity: ", &
    & unitNo=unitNo)
END IF
END PROCEDURE ent_display

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_Read
CHARACTER(*), PARAMETER :: myName = "ent_Read"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[START] Read()')
#endif

SELECT CASE (dim)
CASE (0)
  CALL ReadPointEntity(obj, mshFile, error)
CASE (1)
  CALL ReadCurveEntity(obj, mshFile, error)
CASE (2)
  CALL ReadSurfaceEntity(obj, mshFile, error)
CASE (3)
  CALL ReadVolumeEntity(obj, mshFile, error)
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[END] Read()')
#endif
END PROCEDURE ent_Read

!----------------------------------------------------------------------------
!                                                           ReadPointEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE ReadPointEntity
CALL ReadEntityLine(obj, mshFile, 0_I4B, error)
END PROCEDURE ReadPointEntity

!----------------------------------------------------------------------------
!                                                           ReadCurveEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE ReadCurveEntity
CALL ReadEntityLine(obj, mshFile, 1_I4B, error)
END PROCEDURE ReadCurveEntity

!----------------------------------------------------------------------------
!                                                          ReadSurfaceEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE ReadSurfaceEntity
CALL ReadEntityLine(obj, mshFile, 2_I4B, error)
END PROCEDURE ReadSurfaceEntity

!----------------------------------------------------------------------------
!                                                           ReadVolumeEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE ReadVolumeEntity
CALL ReadEntityLine(obj, mshFile, 3_I4B, error)
END PROCEDURE ReadVolumeEntity

!----------------------------------------------------------------------------
!                                                             ReadEntityLine
!----------------------------------------------------------------------------

! Reads one entity line of dimension dim into obj. The line holds
!
!   uid, box, n, physicalTag(1:n), m, boundingEntity(1:m)
!
! box has 3 coordinates for a point and 6 for the other entities. A point
! has no bounding entities. obj changes only when the whole line is read.
!
! error is 0 on success, -1 if uid, box or n is missing, -2 if physical
! tags are missing, -3 if bounding entities are missing.

SUBROUTINE ReadEntityLine(obj, mshFile, dim, error)
  CLASS(mshEntity_), INTENT(INOUT) :: obj
  CLASS(TxtFile_), INTENT(INOUT) :: mshFile
  INTEGER(I4B), INTENT(IN) :: dim
  INTEGER(I4B), INTENT(INOUT) :: error

  ! Define internal variables
  CHARACTER(*), PARAMETER :: myName = "ReadEntityLine()"
  INTEGER(I4B) :: uid, ierr
  INTEGER(I4B), ALLOCATABLE :: tags(:), bounds(:)
  REAL(DFP) :: box(6)
  TYPE(String) :: aline
  CHARACTER(256) :: msg

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START]')
#endif

  ! ReadLine returns a negative iostat at the end of each line
  msg = ""
  CALL mshFile%ReadLine(val=aline, iostat=ierr)

  IF (ierr .GT. 0) THEN
    error = -1
  ELSE
    CALL ParseEntityLine(aline%chars()//" ", dim, uid, box, tags, &
                         bounds, error, msg)
  END IF

  IF (error .NE. 0) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Could not read the entity'// &
                      ' line, dim = '//ToString(dim)// &
                      ', error = '//ToString(error)// &
                      ' :: IOMSG='//TRIM(msg))
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END]')
#endif
    RETURN
  END IF

  obj%xiDim = dim
  obj%uid = uid

  IF (dim .EQ. 0) THEN
    obj%x = box(1)
    obj%y = box(2)
    obj%z = box(3)
  ELSE
    obj%minX = box(1)
    obj%minY = box(2)
    obj%minZ = box(3)
    obj%maxX = box(4)
    obj%maxY = box(5)
    obj%maxZ = box(6)
  END IF

  ! Empty lists stay unallocated
  IF (ALLOCATED(obj%physicalTag)) DEALLOCATE (obj%physicalTag)
  IF (ALLOCATED(obj%boundingEntity)) DEALLOCATE (obj%boundingEntity)
  IF (SIZE(tags) .GT. 0) THEN
    CALL MOVE_ALLOC(from=tags, to=obj%physicalTag)
  END IF
  IF (SIZE(bounds) .GT. 0) THEN
    CALL MOVE_ALLOC(from=bounds, to=obj%boundingEntity)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END]')
#endif
END SUBROUTINE ReadEntityLine

!----------------------------------------------------------------------------
!                                                            ParseEntityLine
!----------------------------------------------------------------------------

! Splits an entity line into its values, see ReadEntityLine for the format
! and the values of error. Each READ starts again from the first value,
! because the size of a list is known only after its count is read.

SUBROUTINE ParseEntityLine(record, dim, uid, box, tags, bounds, error, msg)
  CHARACTER(*), INTENT(IN) :: record
  INTEGER(I4B), INTENT(IN) :: dim
  INTEGER(I4B), INTENT(OUT) :: uid
  REAL(DFP), INTENT(OUT) :: box(6)
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: tags(:)
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: bounds(:)
  INTEGER(I4B), INTENT(OUT) :: error
  CHARACTER(*), INTENT(INOUT) :: msg

  INTEGER(I4B) :: n, m, nbox, ierr

  box = 0.0_DFP
  nbox = 6
  IF (dim .EQ. 0) nbox = 3

  error = -1
  READ (record, *, IOSTAT=ierr, IOMSG=msg) uid, box(1:nbox), n
  IF (ierr .NE. 0) RETURN

  error = -2
  ALLOCATE (tags(n))
  READ (record, *, IOSTAT=ierr, IOMSG=msg) uid, box(1:nbox), n, tags
  IF (ierr .NE. 0) RETURN

  m = 0
  IF (dim .NE. 0) THEN
    error = -3
    READ (record, *, IOSTAT=ierr, IOMSG=msg) uid, box(1:nbox), n, tags, m
    IF (ierr .NE. 0) RETURN
  END IF

  ALLOCATE (bounds(m))
  IF (m .GT. 0) THEN
    READ (record, *, IOSTAT=ierr, IOMSG=msg) uid, box(1:nbox), n, tags, &
      m, bounds
    IF (ierr .NE. 0) RETURN
  END IF

  error = 0
END SUBROUTINE ParseEntityLine

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getIndex
! Define internal variables
INTEGER(I4B) :: j, tSize
ans = 0
tSize = SIZE(mshEntities)
DO j = 1, tSize
  IF (mshEntities(j)%UiD .EQ. uid) THEN
    ans = j
    EXIT
  END IF
END DO
END PROCEDURE ent_getIndex

!----------------------------------------------------------------------------
!                                                      getTotalPhysicalTags
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getTotalPhysicalTags
IF (ALLOCATED(obj%physicalTag)) THEN
  ans = SIZE(obj%physicalTag)
ELSE
  ans = 0
END IF
END PROCEDURE ent_getTotalPhysicalTags

!----------------------------------------------------------------------------
!                                                      getTotalBoundingTags
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getTotalBoundingTags
IF (ALLOCATED(obj%BoundingEntity)) THEN
  ans = SIZE(obj%BoundingEntity)
ELSE
  ans = 0
END IF
END PROCEDURE ent_getTotalBoundingTags

!----------------------------------------------------------------------------
!                                                           getTotalElements
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getTotalElements
IF (ALLOCATED(obj%ElemNumber)) THEN
  ans = SIZE(obj%ElemNumber)
ELSE
  ans = 0
END IF
END PROCEDURE ent_getTotalElements

!----------------------------------------------------------------------------
!                                                           getTotalNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getTotalIntNodes
IF (ALLOCATED(obj%IntNodeNumber)) THEN
  ans = SIZE(obj%IntNodeNumber)
ELSE
  ans = 0
END IF
END PROCEDURE ent_getTotalIntNodes

!----------------------------------------------------------------------------
!                                                           getPhysicalTag
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getPhysicalTag
IF (ALLOCATED(obj%physicalTag)) THEN
  ans = obj%physicalTag
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE ent_getPhysicalTag

!----------------------------------------------------------------------------
!                                                            setIntNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_setIntNodeNumber
obj%IntNodeNumber = IntNodeNumber
END PROCEDURE ent_setIntNodeNumber

!----------------------------------------------------------------------------
!                                                              setNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_setNodeCoord
obj%NodeCoord = NodeCoord
END PROCEDURE ent_setNodeCoord

!----------------------------------------------------------------------------
!                                                                setElemType
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_setElemType
obj%ElemType = ElemType
END PROCEDURE ent_setElemType

!----------------------------------------------------------------------------
!                                                             setElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_setElemNumber
obj%ElemNumber = ElemNumber
END PROCEDURE ent_setElemNumber

!----------------------------------------------------------------------------
!                                                            setConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_setConnectivity
obj%Connectivity = Connectivity
END PROCEDURE ent_setConnectivity

!----------------------------------------------------------------------------
!                                                                 getUid
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getUid
ans = obj%Uid
END PROCEDURE ent_getUid

!----------------------------------------------------------------------------
!                                                                 getXiDim
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getXiDim
ans = obj%XiDim
END PROCEDURE ent_getXiDim

!----------------------------------------------------------------------------
!                                                               getElemType
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getElemType
ans = obj%ElemType
END PROCEDURE ent_getElemType

!----------------------------------------------------------------------------
!                                                                 getMinX
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getMinX
ans = obj%MinX
END PROCEDURE ent_getMinX

!----------------------------------------------------------------------------
!                                                                 getMinY
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getMinY
ans = obj%MinY
END PROCEDURE ent_getMinY

!----------------------------------------------------------------------------
!                                                                 getMinZ
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getMinZ
ans = obj%MinZ
END PROCEDURE ent_getMinZ

!----------------------------------------------------------------------------
!                                                                 getMaxX
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getMaxX
ans = obj%MaxX
END PROCEDURE ent_getMaxX

!----------------------------------------------------------------------------
!                                                                 getMaxY
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getMaxY
ans = obj%MaxY
END PROCEDURE ent_getMaxY

!----------------------------------------------------------------------------
!                                                                 getMaxZ
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getMaxZ
ans = obj%MaxZ
END PROCEDURE ent_getMaxZ

!----------------------------------------------------------------------------
!                                                                 getX
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getX
ans = obj%X
END PROCEDURE ent_getX

!----------------------------------------------------------------------------
!                                                                 getY
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getY
ans = obj%Y
END PROCEDURE ent_getY

!----------------------------------------------------------------------------
!                                                                 getZ
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getZ
ans = obj%Z
END PROCEDURE ent_getZ

!----------------------------------------------------------------------------
!                                                               getNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getNodeCoord
IF (ALLOCATED(obj%NodeCoord)) THEN
  ans = obj%NodeCoord
ELSE
  ALLOCATE (ans(0, 0))
END IF
END PROCEDURE ent_getNodeCoord

!----------------------------------------------------------------------------
!                                                          getIntNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getIntNodeNumber
IF (ALLOCATED(obj%IntNodeNumber)) THEN
  ans = Obj%IntNodeNumber
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE ent_getIntNodeNumber

!----------------------------------------------------------------------------
!                                                            getElemNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getElemNumber
IF (ALLOCATED(obj%ElemNumber)) THEN
  ans = Obj%ElemNumber
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE ent_getElemNumber

!----------------------------------------------------------------------------
!                                                         getBoundingEntity
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getBoundingEntity
IF (ALLOCATED(obj%boundingEntity)) THEN
  ans = Obj%boundingEntity
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE ent_getBoundingEntity

!----------------------------------------------------------------------------
!                                                           getConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getConnectivity_a
Ans = obj%Connectivity(:, elemNum)
END PROCEDURE ent_getConnectivity_a

!----------------------------------------------------------------------------
!                                                           getConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE ent_getConnectivity_b
IF (ALLOCATED(obj%Connectivity)) THEN
  ans = Obj%Connectivity
ELSE
  ALLOCATE (ans(0, 0))
END IF
END PROCEDURE ent_getConnectivity_b

END SUBMODULE Methods
