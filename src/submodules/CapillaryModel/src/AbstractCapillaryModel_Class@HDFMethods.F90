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
! summary: HDF5 methods of AbstractCapillaryModel_

SUBMODULE(AbstractCapillaryModel_Class) HDFMethods
USE HDF5FileUtility, ONLY: HDF5ReadScalar
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "AbstractCapillaryModel_Class@HDFMethods.F90"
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

! an empty text or array cannot be written, so it is left out
astr = TRIM(obj%name)
IF (astr%LEN_TRIM() .GT. 0) THEN
  CALL hdf5%WRITE(dsetname=group//"/StringR0/name", vals=astr)
END IF

CALL hdf5%WRITE(dsetname=group//"/IntR0/totalParameters", &
                vals=obj%totalParameters)
IF (obj%totalParameters .GT. 0) THEN
  CALL hdf5%WRITE(dsetname=group//"/RealR1/params", &
                  vals=obj%params(1:obj%totalParameters))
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
LOGICAL(LGT) :: isok
#endif

TYPE(String) :: astr
REAL(DFP), ALLOCATABLE :: params(:)
INTEGER(I4B) :: tsize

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

astr = ""
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=astr, group=group//"/StringR0", &
                    fieldname="name", check=math%no)
CALL HDF5ReadScalar(hdf5=hdf5, VALUE=tsize, group=group//"/IntR0", &
                    fieldname="totalParameters", check=math%yes)

IF (tsize .GT. 0) THEN
  CALL hdf5%READ(dsetname=group//"/RealR1/params", vals=params)
ELSE
  ALLOCATE (params(0))
END IF

! Initiate also sets the names of the parameters
CALL obj%Initiate(modelName=astr%chars(), params=params, &
                  totalParameters=tsize)
DEALLOCATE (params)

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
