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

SUBMODULE(STScalarField_Class) ConstructorMethods
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldDeallocate
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldInitiate
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldSetParam
USE ArangeUtility, ONLY: Arange
USE Display_Method, ONLY: ToString
USE ReallocateUtility, ONLY: Reallocate
USE SafeSizeUtility, ONLY: SafeSize
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "STScalarField_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif
INTEGER(I4B) :: tsize, ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%IsInitiated()) THEN
  CALL obj%DEALLOCATE()
END IF

CALL AbstractNodeFieldInitiate( &
  obj=obj, obj2=obj2, copyFull=copyFull, copyStructure=copyStructure, &
  usePointer=usePointer)

SELECT TYPE (obj2)
CLASS IS (STScalarField_)
  obj%timeCompo = obj2%timeCompo

  tsize = SafeSize(obj2%idofs)
  CALL Reallocate(obj%idofs, tsize)
  DO ii = 1, tsize
    obj%idofs(ii) = obj2%idofs(ii)
  END DO

#ifdef DEBUG_VER
CLASS DEFAULT
  CALL AssertError1(math%no, myName, &
                    "obj2 is not a STScalarField_ or a child of it")
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                   Initiate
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

! Handle timefedof and timeCompo
! we can compute timeCompo from timefedof as well as from timeCompo
! so let's do it

timeCompoMade = .FALSE.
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
  timeCompoMade = .TRUE.
END IF

obj%timeCompo = dof_timeCompo(1)

CALL Reallocate(obj%idofs, obj%timeCompo)
obj%idofs = Arange(1_I4B, obj%timeCompo)

dof_names(1) = name(1:1)
dof_tNodes(1) = fedof%GetTotalDOF()
dof_spaceCompo(1) = 1_I4B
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
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%timeCompo = 0_I4B
IF (ALLOCATED(obj%idofs)) DEALLOCATE (obj%idofs)
CALL AbstractNodeFieldDeallocate(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Ptr_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Ptr_Vector()"
#endif
#include "../../include/deallocate_vector_ptr.F90"
END PROCEDURE obj_Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                           SafeAlllocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_STScalarFieldSafeAllocate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_STScalarFieldSafeAllocate1()"
#endif

TYPE(STScalarFieldPointer_), ALLOCATABLE :: temp(:)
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
END PROCEDURE obj_STScalarFieldSafeAllocate1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
