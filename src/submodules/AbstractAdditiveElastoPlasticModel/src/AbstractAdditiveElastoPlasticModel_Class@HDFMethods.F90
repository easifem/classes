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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: HDF5 methods of AbstractAdditiveElastoPlasticModel_

SUBMODULE(AbstractAdditiveElastoPlasticModel_Class) HDFMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractAdditiveElastoPlasticModel_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
#endif

TYPE(String) :: astr
REAL(DFP), ALLOCATABLE :: props(:)
INTEGER(I4B) :: ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsOpen()
CALL AssertError1(isok, myName, 'HDF5 file is not opened')

isok = hdf5%IsWrite()
CALL AssertError1(isok, myName, 'HDF5 file does not have write permission')
#endif

! an empty text cannot be written, so it is left out
astr = obj%GetName()
IF (astr%LEN_TRIM() .GT. 0) THEN
  CALL hdf5%WRITE(dsetname=group//"/StringR0/name", vals=astr)
END IF

DO ii = 1, obj%GetTotalInputs()
  astr = obj%GetInputPropName(ii)
  IF (astr%LEN_TRIM() .GT. 0) THEN
    CALL hdf5%WRITE(dsetname=group//"/StringR0/"//obj%GetInputName(ii)// &
                    "Name", vals=astr)
  END IF
END DO

CALL hdf5%WRITE(dsetname=group//"/BoolR0/isInitiated", &
                vals=obj%IsInitiated())
CALL hdf5%WRITE(dsetname=group//"/BoolR0/isPlaneStress", &
                vals=obj%IsPlaneStress())
CALL hdf5%WRITE(dsetname=group//"/BoolR0/isPlaneStrain", &
                vals=obj%IsPlaneStrain())

props = obj%GetDefaultProps()
IF (SIZE(props) .GT. 0) THEN
  CALL hdf5%WRITE(dsetname=group//"/RealR1/defaultProps", vals=props)
END IF

isok = ALLOCATED(obj%elastic)
IF (isok) THEN
#ifdef DEBUG_VER
  SELECT TYPE (elastic => obj%elastic)
  TYPE IS (LinearElasticModel_)
  CLASS DEFAULT
    CALL AssertError1(math%no, myName, &
                      'the elastic model should be a LinearElasticModel_')
  END SELECT
#endif
  CALL obj%elastic%Export(hdf5=hdf5, group=group//"/elastic")
END IF

CALL obj%ExportPlasticOption(hdf5=hdf5, group=group)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                     Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

TYPE(String) :: astr
TYPE(LinearElasticModel_) :: linear
REAL(DFP), ALLOCATABLE :: props(:)
INTEGER(I4B) :: ii
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = hdf5%IsOpen()
CALL AssertError1(isok, myName, 'HDF5 file is not opened')

isok = hdf5%IsRead()
CALL AssertError1(isok, myName, 'HDF5 file does not have read permission')
#endif

CALL obj%DEALLOCATE()

astr = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=astr, group=group//"/StringR0", &
                    fieldname="name", check=math%no)
CALL obj%SetName(astr%chars())

! the elastic model and the plastic options set the number of parameters
! and inputs, so they come first
isok = hdf5%PathExists(group//"/elastic")
IF (isok) THEN
  CALL linear%IMPORT(hdf5=hdf5, group=group//"/elastic")
  CALL obj%SetElasticModel(linear)
  CALL linear%DEALLOCATE()
END IF

CALL obj%ImportPlasticOption(hdf5=hdf5, group=group)

DO ii = 1, obj%GetTotalInputs()
  astr = ""
  CALL HDF5ReadScalar(hdf5=hdf5, VALUE=astr, group=group//"/StringR0", &
                      fieldname=obj%GetInputName(ii)//"Name", check=math%no)
  CALL obj%SetInputPropName(indx=ii, name=astr%chars())
END DO

isok = hdf5%PathExists(group//"/RealR1/defaultProps")
IF (isok) THEN
  CALL hdf5%READ(dsetname=group//"/RealR1/defaultProps", vals=props)
  CALL obj%SetDefaultProps(props=props)
END IF

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=isok, group=group//"/BoolR0", &
                    fieldname="isPlaneStress", check=math%yes)
CALL obj%SetPlaneStress(isok)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=isok, group=group//"/BoolR0", &
                    fieldname="isPlaneStrain", check=math%yes)
CALL obj%SetPlaneStrain(isok)

CALL HDF5ReadScalar(hdf5=hdf5, VALUE=isok, group=group//"/BoolR0", &
                    fieldname="isInitiated", check=math%yes)
CALL obj%SetIsInitiated(isok)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                        ExportPlasticOption
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ExportPlasticOption
END PROCEDURE obj_ExportPlasticOption

!----------------------------------------------------------------------------
!                                                        ImportPlasticOption
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportPlasticOption
END PROCEDURE obj_ImportPlasticOption

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
