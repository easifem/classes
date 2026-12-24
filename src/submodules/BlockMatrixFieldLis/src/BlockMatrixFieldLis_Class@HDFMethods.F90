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

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: HDF5 import and export methods of BlockMatrixFieldLis_

SUBMODULE(BlockMatrixFieldLis_Class) HDFMethods
USE String_Class, ONLY: String
IMPLICIT NONE

#include "lisf.h"

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BlockMatrixFieldLis_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
#endif

TYPE(String) :: dname
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%BlockMatrixField_%Export(hdf5=hdf5, group=group)

isok = ALLOCATED(obj%lis_ia)
IF (isok) THEN
  dname = TRIM(group)//"/lis_ia"
  CALL hdf5%WRITE(dsetname=dname%chars(), vals=obj%lis_ia)
END IF

isok = ALLOCATED(obj%lis_ja)
IF (isok) THEN
  dname = TRIM(group)//"/lis_ja"
  CALL hdf5%WRITE(dsetname=dname%chars(), vals=obj%lis_ja)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                      Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%BlockMatrixField_%IMPORT( &
  hdf5=hdf5, group=group, rowFedof=rowFedof, rowFedofs=rowFedofs, &
  rowGeoFedof=rowGeoFedof, rowGeoFedofs=rowGeoFedofs, colFedof=colFedof, &
  colFedofs=colFedofs, colGeoFedof=colGeoFedof, colGeoFedofs=colGeoFedofs)

CALL MakeLisMatrix( &
  mat=obj%mat, comm=obj%comm, local_n=obj%local_n, global_n=obj%global_n, &
  ia=obj%lis_ia, ja=obj%lis_ja, lis_ptr=obj%lis_ptr, is=obj%is, ie=obj%ie)

! The imported field with the Dirichlet submatrix also needs its LIS
! submatrix
IF (obj%isSubmatInit) THEN
  CALL MakeLisMatrix( &
    mat=obj%submat, comm=obj%comm, local_n=obj%local_n, &
    global_n=obj%global_n, ia=obj%submat_lis_ia, ja=obj%submat_lis_ja, &
    lis_ptr=obj%submat_lis_ptr, is=obj%submat_is, ie=obj%submat_ie)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
