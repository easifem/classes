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

SUBMODULE(AbstractMaterial_Class) HDFMethods
USE HashTables, ONLY: HashKey_
USE HashTables, ONLY: HashTableIter
USE HashTables, ONLY: HashTableIter_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "AbstractMaterial_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
LOGICAL(LGT) :: isok
#endif

TYPE(String) :: dsetname
TYPE(String), ALLOCATABLE :: propNames(:)
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInit
CALL AssertError1(isok, myName, &
     'Instance of AbstractMaterial_ or its child-class is not initiated, &
     &initiate it first.')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsOpen()
CALL AssertError1(isok, myName, 'HDF5 file is not opened')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsWrite()
CALL AssertError1(isok, myName, 'HDF5 file does not have write permission')
#endif

! name
dsetname = TRIM(group)//"/name"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=obj%name)

IF (obj%tProperties .EQ. 0) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

! property names, in the order of matProps
CALL GetPropNames(obj=obj, propNames=propNames)
dsetname = TRIM(group)//"/StringR1/propNames"
CALL hdf5%WRITE(dsetname=dsetname%chars(), vals=propNames)

! one user function per property
DO ii = 1, obj%tProperties
  dsetname = TRIM(group)//"/UserFunctionR0/"//propNames(ii)
  CALL obj%matProps(ii)%ptr%Export(hdf5=hdf5, group=dsetname%chars())
END DO

DEALLOCATE (propNames)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                 Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

TYPE(String) :: dsetname
TYPE(String), ALLOCATABLE :: propNames(:)
TYPE(UserFunction_), POINTER :: ptr
INTEGER(I4B) :: ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. obj%isInit
CALL AssertError1(isok, myName, &
  'Instance of AbstractMaterial_ or its child is already initiated, &
  &Deallocate it first!')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsOpen()
CALL AssertError1(isok, myName, 'HDF5 file is not opened')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsRead()
CALL AssertError1(isok, myName, 'HDF5 file does not have read permission')
#endif

! name
dsetname = TRIM(group)//"/name"
#ifdef DEBUG_VER
isok = hdf5%PathExists(dsetname%chars())
CALL AssertError1(isok, myName, dsetname//' is not present')
#endif
CALL hdf5%READ(dsetname=dsetname%chars(), vals=obj%name)
obj%isInit = .TRUE.

! property names: absent for a material without properties
dsetname = TRIM(group)//"/StringR1/propNames"
isok = hdf5%PathExists(dsetname%chars())
IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL hdf5%READ(dsetname=dsetname%chars(), vals=propNames)
CALL obj%AddMaterial(name=propNames)

! one user function per property
DO ii = 1, SIZE(propNames)
  ptr => obj%GetMaterialPointer(name=propNames(ii)%chars())
  dsetname = TRIM(group)//"/UserFunctionR0/"//propNames(ii)
  CALL ptr%IMPORT(hdf5=hdf5, group=dsetname%chars())
END DO

ptr => NULL()
DEALLOCATE (propNames)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                              GetPropNames
!----------------------------------------------------------------------------

!> Returns the property names; propNames(i) is the name of matProps(i)

SUBROUTINE GetPropNames(obj, propNames)
  CLASS(AbstractMaterial_), INTENT(IN) :: obj
  TYPE(String), ALLOCATABLE, INTENT(OUT) :: propNames(:)

  TYPE(HashTableIter_) :: iter
  CLASS(HashKey_), ALLOCATABLE :: ikey
  CLASS(*), ALLOCATABLE :: idata

  ALLOCATE (propNames(obj%tProperties))

  iter = HashTableIter(obj%tbl)
  DO WHILE (iter%next(ikey, idata))
    SELECT TYPE (indx => idata)
    TYPE IS (INTEGER)
      propNames(indx) = ikey%to_string()
    END SELECT
  END DO
END SUBROUTINE GetPropNames

!----------------------------------------------------------------------------
!                                                           Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
