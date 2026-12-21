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

SUBMODULE(STVectorField_Class) ConstructorMethods
USE Display_Method, ONLY: ToString
USE FPL_Method, ONLY: Set, GetValue
USE String_Class, ONLY: String
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldSetParam
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldInitiate
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldDeallocate
USE ReallocateUtility, ONLY: Reallocate
USE SafeSizeUtility, ONLY: SafeSize
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "STVectorField_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif
INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractNodeFieldInitiate( &
  obj=obj, obj2=obj2, copyFull=copyFull, copyStructure=copyStructure, &
  usePointer=usePointer)

SELECT TYPE (obj2); CLASS IS (STVectorField_)
  obj%spaceCompo = obj2%spaceCompo
  obj%timeCompo = obj2%timeCompo

  tsize = SafeSize(obj2%idofs)
  CALL Reallocate(obj%idofs, tsize)
  DO ii = 1, tsize
    obj%idofs(ii) = obj2%idofs(ii)
  END DO

  tsize = SafeSize(obj2%space_idofs)
  CALL Reallocate(obj%space_idofs, tsize)
  DO ii = 1, tsize
    obj%space_idofs(ii) = obj2%space_idofs(ii)
  END DO

  tsize = SafeSize(obj2%time_idofs)
  CALL Reallocate(obj%time_idofs, tsize)
  DO ii = 1, tsize
    obj%time_idofs(ii) = obj2%time_idofs(ii)
  END DO
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
#endif

CHARACTER(1) :: dof_names(1)
INTEGER(I4B) :: dof_tNodes(1), dof_tsize, dof_spaceCompo(1), &
                dof_timeCompo(1), dof_tPhysicalVarNames
LOGICAL(LGT) :: istimefedof, isok, timeCompoMade

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

timeCompoMade = math%no
istimefedof = PRESENT(timefedof)
IF (istimefedof) THEN
  timeCompoMade = timefedof%IsInitiated()
  IF (timeCompoMade) dof_timeCompo(1) = timefedof%GetTotalDOF()
END IF

IF (.NOT. timeCompoMade) THEN
#ifdef DEBUG_VER
  isok = PRESENT(timeCompo)
  CALL AssertError1(isok, myName, "timeCompo is not present")
#endif
  dof_timeCompo(1) = timeCompo
  timeCompoMade = math%yes
END IF

dof_spaceCompo(1) = spaceCompo

obj%timeCompo = dof_timeCompo(1)
obj%spaceCompo = dof_spaceCompo(1)

CALL Reallocate(obj%space_idofs, obj%spaceCompo)
obj%space_idofs = Arange(1_I4B, obj%spaceCompo)

CALL Reallocate(obj%time_idofs, obj%timeCompo)
obj%time_idofs = Arange(1_I4B, obj%timeCompo)

CALL Reallocate(obj%idofs, obj%timeCompo * obj%spaceCompo)
obj%idofs = Arange(1_I4B, obj%timeCompo * obj%spaceCompo)

dof_names(1) = name(1:1)
dof_tNodes(1) = fedof%GetTotalDOF()
dof_tsize = dof_tNodes(1) * dof_spaceCompo(1) * dof_timeCompo(1)
dof_tPhysicalVarNames = 1_I4B

CALL AbstractNodeFieldInitiate( &
  obj=obj, name=name, engine=engine, fieldType=fieldType, comm=comm, &
  local_n=local_n, global_n=global_n, fedof=fedof, timefedof=timefedof, &
  storageFMT=obj%GetStorageFMT(), spaceCompo=dof_spaceCompo, &
  timeCompo=dof_timeCompo, tPhysicalVarNames=dof_tPhysicalVarNames, &
  physicalVarNames=dof_names, tSize=dof_tsize, tNodes=dof_tNodes, &
  geofedof=geofedof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
obj%spaceCompo = 0_I4B
obj%timeCompo = 0_I4B
IF (ALLOCATED(obj%idofs)) DEALLOCATE (obj%idofs)
IF (ALLOCATED(obj%space_idofs)) DEALLOCATE (obj%space_idofs)
IF (ALLOCATED(obj%time_idofs)) DEALLOCATE (obj%time_idofs)
CALL AbstractNodeFieldDeallocate(obj)
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                           Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Ptr_Vector
INTEGER(I4B) :: ii
IF (ALLOCATED(obj)) THEN
  DO ii = 1, SIZE(obj)
    IF (ASSOCIATED(obj(ii)%ptr)) THEN
      CALL obj(ii)%ptr%DEALLOCATE()
      obj(ii)%ptr => NULL()
    END IF
  END DO
  DEALLOCATE (obj)
END IF
END PROCEDURE obj_Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                   VectorFieldSafeAllocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_STVectorFieldSafeAllocate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_STVectorFieldSafeAllocate1()"
#endif

TYPE(STVectorFieldPointer_), ALLOCATABLE :: temp(:)
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = ALLOCATED(obj)
IF (.NOT. isok) THEN
  ALLOCATE (obj(newsize))

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

tsize = SIZE(obj)
isok = tsize .LT. newsize
IF (isok) THEN
  ! grow the vector and keep its pointers; the fields are not changed
  ALLOCATE (temp(newsize))
  DO ii = 1, tsize
    temp(ii)%ptr => obj(ii)%ptr
  END DO
  CALL MOVE_ALLOC(FROM=temp, TO=obj)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_STVectorFieldSafeAllocate1

!----------------------------------------------------------------------------
!                                                             Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
