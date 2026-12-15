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

SUBMODULE(MSHFile_Class) Methods
USE BaseMethod
USE mshEntity_Class, ONLY: GetIndex
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE msh_Final
CALL obj%DEALLOCATE()
END PROCEDURE msh_Final

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE msh_Deallocate
INTEGER(I4B) :: ii
CHARACTER(*), PARAMETER :: myName="msh_Deallocate()"

CALL obj%FORMAT%DEALLOCATE()
CALL obj%PhysicalNames%DEALLOCATE()
CALL obj%Nodes%DEALLOCATE()
CALL obj%Elements%DEALLOCATE()
IF (ALLOCATED(obj%PointEntities)) THEN
  DO ii = 1, SIZE(obj%PointEntities)
    CALL obj%PointEntities(ii)%DEALLOCATE()
  END DO
  DEALLOCATE (obj%PointEntities)
END IF

IF (ALLOCATED(obj%CurveEntities)) THEN
  DO ii = 1, SIZE(obj%CurveEntities)
    CALL obj%CurveEntities(ii)%DEALLOCATE()
  END DO
  DEALLOCATE (obj%CurveEntities)
END IF

IF (ALLOCATED(obj%SurfaceEntities)) THEN
  DO ii = 1, SIZE(obj%SurfaceEntities)
    CALL obj%SurfaceEntities(ii)%DEALLOCATE()
  END DO
  DEALLOCATE (obj%SurfaceEntities)
END IF

IF (ALLOCATED(obj%VolumeEntities)) THEN
  DO ii = 1, SIZE(obj%VolumeEntities)
    CALL obj%VolumeEntities(ii)%DEALLOCATE()
  END DO
  DEALLOCATE (obj%VolumeEntities)
END IF

obj%nsd = 0
IF (ASSOCIATED(obj%buffer)) DEALLOCATE (obj%buffer)
NULLIFY (obj%buffer)
CALL TxtFileDeallocate(obj, Delete)
END PROCEDURE msh_Deallocate

!----------------------------------------------------------------------------
!                                                                        msh4
!----------------------------------------------------------------------------

! MODULE PROCEDURE msh_constuctor1
!   CALL ans%Initiate( Path, FileName, Extension, NSD )
! END PROCEDURE msh_constuctor1

!----------------------------------------------------------------------------
!                                                            GetEntityIndex
!----------------------------------------------------------------------------

! Returns the position in entities of the entity with the Gmsh tag `tag`.
! In debug mode it raises an error if there is no such entity.

FUNCTION GetEntityIndex(entities, tag) RESULT(ans)
  TYPE(mshEntity_), ALLOCATABLE, INTENT(IN) :: entities(:)
  INTEGER(I4B), INTENT(IN) :: tag
  INTEGER(I4B) :: ans

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "GetEntityIndex()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START]')

  IF (.NOT. ALLOCATED(entities)) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: the mesh has no entities of '// &
                      'the given dimension')
  END IF
#endif

  ans = GetIndex(entities, tag)

#ifdef DEBUG_VER
  IF (ans .EQ. 0) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: no entity has the tag '// &
                      tostring(tag))
  END IF

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END]')
#endif
END FUNCTION GetEntityIndex

!----------------------------------------------------------------------------
!                                                          GetIntNodeNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE msh_GetIntNodeNumber
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "msh_GetIntNodeNumber()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

SELECT CASE (dim)
CASE (0)
  ii = GetEntityIndex(obj%PointEntities, tag)
  ans = obj%PointEntities(ii)%GetIntNodeNumber()

CASE (1)
  ii = GetEntityIndex(obj%CurveEntities, tag)
  ans = obj%CurveEntities(ii)%GetIntNodeNumber()

CASE (2)
  ii = GetEntityIndex(obj%SurfaceEntities, tag)
  ans = obj%SurfaceEntities(ii)%GetIntNodeNumber()

CASE (3)
  ii = GetEntityIndex(obj%VolumeEntities, tag)
  ans = obj%VolumeEntities(ii)%GetIntNodeNumber()

CASE DEFAULT
  ALLOCATE (ans(0))

#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: dim should be from 0 to 3')
#endif

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE msh_GetIntNodeNumber

!----------------------------------------------------------------------------
!                                                              SetNodeCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE msh_SetNodeCoord
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "msh_SetNodeCoord()"
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

SELECT CASE (dim)
CASE (0)
  ii = GetEntityIndex(obj%PointEntities, tag)
  CALL obj%PointEntities(ii)%SetNodeCoord(NodeCoord)

CASE (1)
  ii = GetEntityIndex(obj%CurveEntities, tag)
  CALL obj%CurveEntities(ii)%SetNodeCoord(NodeCoord)

CASE (2)
  ii = GetEntityIndex(obj%SurfaceEntities, tag)
  CALL obj%SurfaceEntities(ii)%SetNodeCoord(NodeCoord)

CASE (3)
  ii = GetEntityIndex(obj%VolumeEntities, tag)
  CALL obj%VolumeEntities(ii)%SetNodeCoord(NodeCoord)

CASE DEFAULT

#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[INTERNAL ERROR] :: dim should be from 0 to 3')
#endif

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE msh_SetNodeCoord

END SUBMODULE Methods
