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

SUBMODULE(MatrixFieldLis_Class) HDFMethods
USE CSRMatrix_Method, ONLY: GetNNZ
USE lis, ONLY: CHKERR
USE lis, ONLY: lis_matrix_assemble
USE lis, ONLY: lis_matrix_create
USE lis, ONLY: lis_matrix_get_range
USE lis, ONLY: lis_matrix_get_size
USE lis, ONLY: lis_matrix_set_csr
USE lis, ONLY: lis_matrix_set_size
USE String_Class, ONLY: String

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixFieldLis_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Export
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

CALL obj%MatrixField_%Export(hdf5=hdf5, group=group)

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
!                                                                    Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

INTEGER(I4B) :: ierr
INTEGER(I4B) :: nnz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%MatrixField_%IMPORT( &
  hdf5=hdf5, group=group, rowFedof=rowFedof, rowFedofs=rowFedofs, &
  rowGeoFedof=rowGeoFedof, rowGeoFedofs=rowGeoFedofs, colFedof=colFedof, &
  colFedofs=colFedofs, colGeoFedof=colGeoFedof, colGeoFedofs=colGeoFedofs)

ierr = lis_matrix_create(obj%comm, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_set_size(obj%lis_ptr, obj%local_n, obj%global_n)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

nnz = GetNNZ(obj%mat)
obj%lis_ia = obj%mat%csr%ia - 1
obj%lis_ja = obj%mat%csr%ja - 1

ierr = lis_matrix_set_csr(nnz, obj%lis_ia, obj%lis_ja, obj%mat%a, obj%lis_ptr)

#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_assemble(obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_get_size(obj%lis_ptr, obj%local_n, obj%global_n)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_get_range(obj%lis_ptr, obj%is, obj%ie)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

! The imported field with the Dirichlet submatrix also needs its LIS
! submatrix
IF (obj%isSubmatInit) THEN
  ierr = lis_matrix_create(obj%comm, obj%submat_lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_set_size(obj%submat_lis_ptr, obj%local_n, obj%global_n)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  nnz = GetNNZ(obj%submat)
  obj%submat_lis_ia = obj%submat%csr%ia - 1
  obj%submat_lis_ja = obj%submat%csr%ja - 1

  ierr = lis_matrix_set_csr(nnz, obj%submat_lis_ia, obj%submat_lis_ja, &
                            obj%submat%a, obj%submat_lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_assemble(obj%submat_lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_get_range(obj%submat_lis_ptr, obj%submat_is, &
                              obj%submat_ie)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif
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
