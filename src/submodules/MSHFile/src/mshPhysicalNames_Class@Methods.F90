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

SUBMODULE(mshPhysicalNames_Class) Methods
USE BaseMethod
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "mshPhysicalNames_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_final
CALL obj%DEALLOCATE()
END PROCEDURE pn_final

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_Deallocate
IF (ALLOCATED(obj%NSD)) DEALLOCATE (obj%NSD)
IF (ALLOCATED(obj%Tag)) DEALLOCATE (obj%Tag)
IF (ALLOCATED(obj%numElements)) DEALLOCATE (obj%numElements)
IF (ALLOCATED(obj%numNodes)) DEALLOCATE (obj%numNodes)
IF (ALLOCATED(obj%Entities)) DEALLOCATE (obj%Entities)
IF (ALLOCATED(obj%PhysicalName)) DEALLOCATE (obj%PhysicalName)
obj%isInitiated = .FALSE.
END PROCEDURE pn_Deallocate

!----------------------------------------------------------------------------
!                                                          GotoTag
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_GotoTag
! Define internal variables
INTEGER(I4B) :: IOSTAT, Reopen, unitNo, icr
CHARACTER(100) :: Dummy
LOGICAL(LGT) :: isNotOpen, isNotRead

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "pn_GotoTag()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

isNotOpen = .NOT. mshFile%isOpen()
isNotRead = .NOT. mshFile%isRead()

IF (isNotOpen .OR. isNotRead) THEN
  error = -1

#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: mshFile is either not opened '// &
                    'or does not have read access!')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END]')
#endif

  RETURN
END IF

Reopen = 0
error = 0

#ifndef Darwin_SYSTEM
  CALL mshFile%REWIND()
#endif

DO
  unitNo = mshFile%getUnitNo()
  READ (unitNo, "(A)", IOSTAT=IOSTAT) Dummy
  IF (IS_IOSTAT_END(IOSTAT)) THEN
    CALL mshFile%setEOFStat(.TRUE.)

#ifdef Darwin_SYSTEM
    CALL mshFile%CLOSE()
    CALL mshFile%OPEN()
#endif

    Reopen = Reopen + 1
  END IF

  ! Remove the carriage return of a file with CRLF line ends
  icr = 0
  IF (IOSTAT .EQ. 0) icr = INDEX(Dummy, ACHAR(13))
  IF (icr .GT. 0) Dummy(icr:) = " "

  IF (IOSTAT .GT. 0 .OR. Reopen .GT. 1) THEN
    error = -2
    EXIT
  ELSE IF (TRIM(ADJUSTL(Dummy)) .EQ. '$PhysicalNames') THEN
    EXIT
  END IF
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE pn_GotoTag

!----------------------------------------------------------------------------
!                                                               ReadFromFile
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_Read
! Define internal variables
INTEGER(I4B) :: IOSTAT, tp, k, unitNo
CHARACTER(maxStrLen) :: dummystr

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "pn_Read()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

! Go to $PhysicalNames
CALL obj%GotoTag(mshFile, error)

IF (error .EQ. 0) THEN

  CALL obj%DEALLOCATE()
  obj%isInitiated = .TRUE.
  unitNo = mshFile%getUnitNo()
  READ (UnitNo, *) tp
  ALLOCATE ( &
    & obj%numElements(tp), &
    & obj%numNodes(tp), &
    & obj%NSD(tp), &
    & obj%Tag(tp), &
    & obj%PhysicalName(tp), &
    & obj%Entities(tp))
  obj%numElements = 0
  obj%numNodes = 0
  DO k = 1, tp
    READ (UnitNo, *, IOSTAT=IOSTAT) obj%NSD(k), &
      & obj%Tag(k), dummystr
    obj%PhysicalName(k) = String(dummystr)
    dummystr = ""
  END DO
ELSE
  obj%isInitiated = .FALSE.
  CALL obj%DEALLOCATE()
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE pn_Read

!----------------------------------------------------------------------------
!                                                               WriteToFile
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_Write
INTEGER(I4B) :: k, tp, iostat
INTEGER(I4B) :: unitNo
CHARACTER(1024) :: iomsg

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "pn_Write()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

IF (obj%isInitiated) THEN

  unitNo = afile%getUnitNo()
  IF (ALLOCATED(obj%NSD)) THEN
    tp = SIZE(obj%NSD)
  ELSEIF (ALLOCATED(obj%tag)) THEN
    tp = SIZE(obj%tag)
  ELSE
    tp = 0
  END IF

  WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) &
   & "$PhysicalNames"

#ifdef DEBUG_VER
  IF (iostat .NE. 0) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'Error in writing $PhysicalNames, msg = '// &
                      TRIM(iomsg))
  END IF
#endif

  WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) &
  & tostring(tp)

#ifdef DEBUG_VER
  IF (iostat .NE. 0) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'Error in writing the number of groups, msg = '// &
                      TRIM(iomsg))
  END IF
#endif

  DO k = 1, tp
    WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) &
      & TRIM(str(obj%NSD(k), .TRUE.)) &
      & //" " &
      & //TRIM(str(obj%Tag(k), .TRUE.)) &
      & //' "' &
      & //TRIM(obj%PhysicalName(k))//'"'

#ifdef DEBUG_VER
    IF (iostat .NE. 0) THEN
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        'Error in writing group '//tostring(k)// &
                        ', msg = '//TRIM(iomsg))
    END IF
#endif

  END DO

  WRITE (unitNo, "( A )", iomsg=iomsg, iostat=iostat) &
    & "$EndPhysicalNames"

#ifdef DEBUG_VER
  IF (iostat .NE. 0) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      'Error in writing $EndPhysicalNames, msg = '// &
                      TRIM(iomsg))
  END IF
#endif

END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE pn_Write

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_Display
! Define internal variables
INTEGER(I4B) :: I, tSize, j, k
TYPE(String) :: Str1, Str2
CHARACTER(:), ALLOCATABLE :: entityTags
! set unit number
IF (obj%isInitiated) THEN
  IF (PRESENT(UnitNo)) THEN
    I = UnitNo
  ELSE
    I = stdout
  END IF
  ! print message
  IF (LEN_TRIM(Msg) .NE. 0) THEN
    WRITE (I, "(A)") TRIM(Msg)
  END IF
  ! get total size info
  tSize = SIZE(obj%NSD)
  IF (tSize .NE. 0) THEN
    ! write header in markdown
    CALL BlankLines(UnitNo=I, NOL=1)
    WRITE (I, "(A)") "| Sr.No. |  NSD  | Physical Tag | Physical Name |&
      & NumElem | NumNodes |"
    WRITE (I, "(A)") "| :---   | :---: | :---:        | :---:          | &
      & :---: | ---: |"
    ! Write entries one by one; Str pads its result with blanks
    DO j = 1, tSize
      Str2 = Str1%Join([ &
        & String("| "//TRIM(Str(j, .TRUE.))), &
        & String(TRIM(Str(obj%NSD(j), .TRUE.))), &
        & String(TRIM(Str(obj%Tag(j), .TRUE.))), &
        & TRIM(obj%PhysicalName(j)), &
        & String(TRIM(Str(obj%numElements(j), .TRUE.))), &
        & String(TRIM(Str(obj%numNodes(j), .TRUE.)))], " | ")
      WRITE (I, "(A)") TRIM(Str2)//" | "
    END DO
    !
    IF (ALLOCATED(obj%Entities)) THEN
      CALL BlankLines(UnitNo=I, NOL=1)
      WRITE (I, "(A)") "Physical Tag to Entities Tag"
      WRITE (I, "(A)") "| Physical Tag | PhysicalName | Entities Tag |"
      WRITE (I, "(A)") "| :--- | :---: | ---: |"
      DO j = 1, SIZE(obj%Entities)
        ! val can be unallocated or longer than the list
        tSize = SIZE(obj%Entities(j))
        entityTags = ""
        DO k = 1, tSize
          IF (k .GT. 1) entityTags = entityTags//", "
          entityTags = entityTags//tostring(obj%Entities(j)%Val(k))
        END DO
        WRITE (I, "(A)") "| "//tostring(obj%Tag(j))//" | "// &
          TRIM(obj%PhysicalName(j))//" | "//entityTags//" |"
      END DO
    END IF
  END IF
END IF
END PROCEDURE pn_Display

!----------------------------------------------------------------------------
!                                                                       Size
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getTotalPhysicalEntities
INTEGER(I4B) :: ii

ans = 0
IF (ALLOCATED(obj%NSD)) THEN
  IF (PRESENT(dim)) THEN
    DO ii = 1, SIZE(dim)
      ! A file can hold groups with a wrong dimension; do not count them
      IF (DIM(ii) .GE. 0 .AND. DIM(ii) .LE. 3) THEN
        ans = ans + COUNT(obj%NSD .EQ. DIM(ii))
      END IF
    END DO
  ELSE
    ans = SIZE(obj%NSD)
  END IF
END IF
END PROCEDURE pn_getTotalPhysicalEntities

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getIndex_a
! Define internal variables
INTEGER(I4B) :: j

ans = 0
IF (ALLOCATED(obj%NSD)) THEN
  DO j = 1, SIZE(obj%NSD)
    IF (obj%PhysicalName(j) .EQ. Name) THEN
      ans = j
      EXIT
    END IF
  END DO
END IF

END PROCEDURE pn_getIndex_a

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getIndex_b
! Define internal variables
INTEGER(I4B) :: i

ans = 0
IF (ALLOCATED(obj%NSD)) THEN
  DO i = 1, SIZE(Name)
    ans(i) = pn_getIndex_a(obj, Name(i))
  END DO
END IF
END PROCEDURE pn_getIndex_b

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getIndex_c
! Define internal variables
INTEGER(I4B) :: k
ans = 0
IF (ALLOCATED(obj%NSD)) THEN
  groupLoop: DO k = 1, SIZE(obj%NSD)
    IF (obj%NSD(k) .EQ. dim .AND. obj%Tag(k) .EQ. Tag) THEN
      ans = k
      EXIT groupLoop
    END IF
  END DO groupLoop
END IF
END PROCEDURE pn_getIndex_c

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getIndex_d
! Define internal variables
INTEGER(I4B) :: tPoints, k, i

tPoints = obj%getTotalPhysicalEntities([dim])

IF (tPoints .NE. 0) THEN
  ALLOCATE (ans(tPoints))
  i = 0
  DO k = 1, SIZE(obj%NSD)
    IF (obj%NSD(k) .EQ. dim) THEN
      i = i + 1
      ans(i) = k
    END IF
  END DO
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE pn_getIndex_d

!----------------------------------------------------------------------------
!                                                                 getIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getIndex_e
INTEGER(I4B) :: i
ans = 0_I4B
DO i = 1, SIZE(tag)
  ans(i) = pn_getIndex_c(obj=obj, dim=dim, tag=tag(i))
END DO
END PROCEDURE pn_getIndex_e

!----------------------------------------------------------------------------
!                                                          getPhysicalNames
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getPhysicalNames
INTEGER(I4B) :: ii, tSize
INTEGER(I4B), ALLOCATABLE :: indx(:)

IF (PRESENT(dim)) THEN
  ! indx is empty if obj holds no data or dim is not in 0 to 3
  indx = pn_getIndex_d(obj=obj, dim=dim)
  tSize = SIZE(indx)
  ALLOCATE (ans(tSize))
  DO ii = 1, tSize
    ans(ii) = TRIM(obj%physicalName(indx(ii)))
  END DO
ELSE
  tSize = 0
  IF (ALLOCATED(obj%physicalName)) tSize = SIZE(obj%physicalName)
  ALLOCATE (ans(tSize))
  DO ii = 1, tSize
    ans(ii) = TRIM(obj%physicalName(ii))
  END DO
END IF
END PROCEDURE pn_getPhysicalNames

!----------------------------------------------------------------------------
!                                                            getPhysicalTags
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getPhysicalTags
INTEGER(I4B) :: ii, tSize
INTEGER(I4B), ALLOCATABLE :: indx(:)

IF (PRESENT(dim)) THEN
  ! indx is empty if obj holds no data or dim is not in 0 to 3
  indx = pn_getIndex_d(obj=obj, dim=dim)
  tSize = SIZE(indx)
  ALLOCATE (ans(tSize))
  DO ii = 1, tSize
    ans(ii) = obj%Tag(indx(ii))
  END DO
ELSE IF (ALLOCATED(obj%Tag)) THEN
  ans = obj%Tag
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE pn_getPhysicalTags

!----------------------------------------------------------------------------
!                                                                 WhoAmI
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_WhoAmI
! Define internal variables
INTEGER(I4B) :: NSD
NSD = obj%NSD(I)
SELECT CASE (NSD)
CASE (0)
  ans = "PhysicalPoint"
CASE (1)
  ans = "PhysicalCurve"
CASE (2)
  ans = "PhysicalSurface"
CASE (3)
  ans = "PhysicalVolume"
CASE DEFAULT
  ans = ""
END SELECT
END PROCEDURE pn_WhoAmI

!----------------------------------------------------------------------------
!                                                            OutputFileName
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_OutputFileName
TYPE(String) :: path, filename, ext

CALL mshFile%getFileParts(path, filename, ext)
ans = &
  &    TRIM(path) &
  & //TRIM(filename) &
  & //"_" &
  & //TRIM(obj%WhoAmI(indx)) &
  & //"_" &
  & //TRIM(obj%PhysicalName(indx)) &
  & //TRIM(ext)
END PROCEDURE pn_OutputFileName

!----------------------------------------------------------------------------
!                                                            AppendEntities
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_AppendEntities
CALL APPEND(obj%Entities(indx), EntityTag)
END PROCEDURE pn_AppendEntities

!----------------------------------------------------------------------------
!                                                           IncNumElements
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_IncNumElements
INTEGER(I4B) :: incr0

incr0 = input(option=incr, default=1)
obj%numElements(indx) = obj%numElements(indx) + incr0
END PROCEDURE pn_IncNumElements

!----------------------------------------------------------------------------
!                                                               getEntities
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getEntities
Ans = get(obj%Entities(indx), TypeIntI4B)
END PROCEDURE pn_getEntities

!----------------------------------------------------------------------------
!                                                           IncNumNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_IncNumNodes
INTEGER(I4B) :: incr0

incr0 = input(option=incr, default=1)
obj%numNodes(indx) = obj%numNodes(indx) + incr0
END PROCEDURE pn_IncNumNodes

!----------------------------------------------------------------------------
!                                                                 getNSD
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getNSD
IF (ALLOCATED(obj%NSD)) THEN
  ans = obj%NSD
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE pn_getNSD

!----------------------------------------------------------------------------
!                                                            getNumElements
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getNumElements
IF (ALLOCATED(obj%numElements)) THEN
  ans = obj%numElements
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE pn_getNumElements

!----------------------------------------------------------------------------
!                                                               getNumNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_getNumNodes
IF (ALLOCATED(obj%numNodes)) THEN
  ans = obj%numNodes
ELSE
  ALLOCATE (ans(0))
END IF
END PROCEDURE pn_getNumNodes

!----------------------------------------------------------------------------
!                                                               setNumNodes
!----------------------------------------------------------------------------

MODULE PROCEDURE pn_setNumNodes
obj%numNodes(indx) = numNode
END PROCEDURE pn_setNumNodes

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
