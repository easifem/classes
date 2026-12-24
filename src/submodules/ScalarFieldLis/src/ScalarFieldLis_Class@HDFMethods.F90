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

SUBMODULE(ScalarFieldLis_Class) HDFMethods
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldGetPointer
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldExport
USE AbstractNodeField_Class, ONLY: AbstractNodeFieldImport
USE EngineOpt_Class, ONLY: TypeEngineOpt
USE lis, ONLY: CHKERR
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_vector_create
USE lis, ONLY: lis_vector_gather
USE lis, ONLY: lis_vector_get_range
USE lis, ONLY: lis_vector_is_null
USE lis, ONLY: lis_vector_scatter
USE lis, ONLY: lis_vector_set_size
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "ScalarFieldLis_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ierr
REAL(DFP), POINTER :: realvec(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ierr = lis_vector_is_null(obj%lis_ptr)

#ifdef DEBUG_VER
isok = ierr .EQ. LIS_FALSE
CALL AssertError1(isok, myName, &
                  "ScalarFieldLis_ is NOT available")
#endif

realvec => AbstractNodeFieldGetPointer(obj)
ierr = lis_vector_gather(obj%lis_ptr, realvec)

#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

NULLIFY (realvec)
CALL AbstractNodeFieldExport(obj=obj, hdf5=hdf5, group=group)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                    Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

INTEGER(I4B) :: ierr
REAL(DFP), POINTER :: realvec(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%IsInitiated()) THEN
  CALL obj%DEALLOCATE()
END IF

! Read the node field data: sizes, DOF data and realVec
CALL AbstractNodeFieldImport(obj=obj, hdf5=hdf5, group=group, &
                             fedof=fedof, fedofs=fedofs, &
                             timefedof=timefedof, timefedofs=timefedofs, &
                             geofedof=geofedof, geofedofs=geofedofs)

! The file may come from a native field
obj%engine = TypeEngineOpt%lis_omp

! Create the LIS vector and copy realVec into it
ierr = lis_vector_create(obj%comm, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_vector_set_size(obj%lis_ptr, obj%local_n, obj%global_n)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_vector_get_range(obj%lis_ptr, obj%is, obj%ie)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

realvec => AbstractNodeFieldGetPointer(obj)
ierr = lis_vector_scatter(realvec, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

NULLIFY (realvec)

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
