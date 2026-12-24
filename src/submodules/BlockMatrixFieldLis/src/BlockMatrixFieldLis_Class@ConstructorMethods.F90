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
! summary: Constructor methods of BlockMatrixFieldLis_

SUBMODULE(BlockMatrixFieldLis_Class) ConstructorMethods
USE CSRMatrix_Method, ONLY: GetNNZ
USE lis, ONLY: CHKERR
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_assemble
USE lis, ONLY: lis_matrix_create
USE lis, ONLY: lis_matrix_destroy
USE lis, ONLY: lis_matrix_get_range
USE lis, ONLY: lis_matrix_get_size
USE lis, ONLY: lis_matrix_is_null
USE lis, ONLY: lis_matrix_set_csr
USE lis, ONLY: lis_matrix_set_size
USE lis, ONLY: lis_matrix_unset
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BlockMatrixFieldLis_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! free the LIS matrix of an earlier Initiate
IF (obj%IsInitiated()) CALL obj%DEALLOCATE()

CALL obj%BlockMatrixField_%Initiate( &
  obj2=obj2, copyFull=copyFull, copyStructure=copyStructure, &
  usePointer=usePointer)

CALL MakeLisMatrix( &
  mat=obj%mat, comm=obj%comm, local_n=obj%local_n, global_n=obj%global_n, &
  ia=obj%lis_ia, ja=obj%lis_ja, lis_ptr=obj%lis_ptr, is=obj%is, ie=obj%ie)

! A copy of a matrix field with the Dirichlet submatrix also needs
! its own LIS submatrix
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
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! free the LIS matrix of an earlier Initiate
IF (obj%IsInitiated()) CALL obj%DEALLOCATE()

CALL obj%BlockMatrixField_%Initiate(rowObj=rowObj, colObj=colObj)

! LIS matrix with local_n rows; the CSR column indices may go up to
! the number of columns of obj (rectangle matrix)
CALL MakeLisMatrix( &
  mat=obj%mat, comm=obj%comm, local_n=obj%local_n, global_n=obj%global_n, &
  ia=obj%lis_ia, ja=obj%lis_ja, lis_ptr=obj%lis_ptr, is=obj%is, ie=obj%ie)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                               MakeLisMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE MakeLisMatrix
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "MakeLisMatrix()"
#endif

INTEGER(I4B) :: ierr, nnz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ierr = lis_matrix_create(comm, lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_set_size(lis_ptr, local_n, global_n)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

! LIS uses zero-based indices
nnz = GetNNZ(mat)
ia = mat%csr%ia - 1
ja = mat%csr%ja - 1

ierr = lis_matrix_set_csr(nnz, ia, ja, mat%a, lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_assemble(lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_get_size(lis_ptr, local_n, global_n)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_get_range(lis_ptr, is, ie)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE MakeLisMatrix

!----------------------------------------------------------------------------
!                                                               FreeLisMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE FreeLisMatrix
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "FreeLisMatrix()"
#endif

INTEGER(I4B) :: ierr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! a null pointer means that there is no LIS matrix
isok = lis_matrix_is_null(lis_ptr) .EQ. LIS_FALSE
IF (isok) THEN
  ierr = lis_matrix_unset(lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_destroy(lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE FreeLisMatrix

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL FreeLisMatrix(obj%lis_ptr)
CALL FreeLisMatrix(obj%submat_lis_ptr)

IF (ALLOCATED(obj%lis_ia)) DEALLOCATE (obj%lis_ia)
IF (ALLOCATED(obj%lis_ja)) DEALLOCATE (obj%lis_ja)
IF (ALLOCATED(obj%submat_lis_ia)) DEALLOCATE (obj%submat_lis_ia)
IF (ALLOCATED(obj%submat_lis_ja)) DEALLOCATE (obj%submat_lis_ja)

obj%submat_is = 0
obj%submat_ie = 0

CALL obj%BlockMatrixField_%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                       Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
