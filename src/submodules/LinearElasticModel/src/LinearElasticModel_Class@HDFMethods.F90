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
! date: 2026-12-21
! summary: HDF5 methods of LinearElasticModel_

SUBMODULE(LinearElasticModel_Class) HDFMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LinearElasticModel_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
LOGICAL(LGT) :: isok
#endif

TYPE(String) :: astr
REAL(DFP) :: props(TypeElasticityOpt%nAnisotropicProps)
INTEGER(I4B) :: ii, tsize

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

astr = TypeElasticityOpt%ToString(obj%elasticityType)
CALL hdf5%WRITE(dsetname=group//"/StringR0/elasticity", vals=astr)

DO ii = 1, obj%GetTotalInputs()
  astr = obj%GetInputPropName(ii)
  IF (astr%LEN_TRIM() .GT. 0) THEN
    CALL hdf5%WRITE(dsetname=group//"/StringR0/"//obj%GetInputName(ii)// &
                    "Name", vals=astr)
  END IF
END DO

CALL hdf5%WRITE(dsetname=group//"/IntR0/symmetryAxis", &
                vals=obj%symmetryAxis)
CALL hdf5%WRITE(dsetname=group//"/BoolR0/isInitiated", &
                vals=obj%IsInitiated())
CALL hdf5%WRITE(dsetname=group//"/BoolR0/isPlaneStress", &
                vals=obj%IsPlaneStress())
CALL hdf5%WRITE(dsetname=group//"/BoolR0/isPlaneStrain", &
                vals=obj%IsPlaneStrain())

CALL obj%GetDefaultProps_(ans=props, tsize=tsize)
IF (tsize .GT. 0) THEN
  CALL hdf5%WRITE(dsetname=group//"/RealR1/defaultProps", &
                  vals=props(1:tsize))
END IF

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
REAL(DFP), ALLOCATABLE :: props(:)
INTEGER(I4B) :: ii, symmetryAxis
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

! the elasticity type first: the parameters and the inputs depend on it
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=astr, group=group//"/StringR0", &
                    fieldname="elasticity", check=math%yes)
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=symmetryAxis, group=group//"/IntR0", &
                    fieldname="symmetryAxis", check=math%yes)
CALL obj%SetElasticityType( &
  elasticityType=TypeElasticityOpt%ToNumber(astr%chars()), &
  symmetryAxis=symmetryAxis)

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
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
