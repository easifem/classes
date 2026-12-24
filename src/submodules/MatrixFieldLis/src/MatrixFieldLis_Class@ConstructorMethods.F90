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
! summary: Constructor methods of MatrixFieldLis_

SUBMODULE(MatrixFieldLis_Class) ConstructorMethods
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
                           "MatrixFieldLis_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif

INTEGER(I4B) :: ierr
INTEGER(I4B) :: nnz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! free the LIS matrix of an earlier Initiate
IF (obj%IsInitiated()) CALL obj%DEALLOCATE()

CALL obj%MatrixField_%Initiate(obj2=obj2, copyFull=copyFull, &
                               copyStructure=copyStructure, &
                               usePointer=usePointer)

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

! A copy of a matrix field with the Dirichlet submatrix also needs
! its own LIS submatrix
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
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
#endif

INTEGER(I4B) :: ierr
INTEGER(I4B) :: nnz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! free the LIS matrix of an earlier Initiate
IF (obj%IsInitiated()) CALL obj%DEALLOCATE()

CALL obj%MatrixField_%Initiate(rowObj=rowObj, colObj=colObj)

! LIS matrix with local_n rows; the CSR column indices may go up to
! the number of columns of obj (rectangle matrix)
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

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

INTEGER(I4B) :: ierr
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = obj%IsInitiated()
IF (isok) THEN
  ierr = lis_matrix_unset(obj%lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_destroy(obj%lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif
END IF

! the LIS submatrix exists only if it was made
isok = lis_matrix_is_null(obj%submat_lis_ptr) .EQ. LIS_FALSE
IF (isok) THEN
  ierr = lis_matrix_unset(obj%submat_lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_destroy(obj%submat_lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif
END IF

IF (ALLOCATED(obj%lis_ia)) DEALLOCATE (obj%lis_ia)
IF (ALLOCATED(obj%lis_ja)) DEALLOCATE (obj%lis_ja)
IF (ALLOCATED(obj%submat_lis_ia)) DEALLOCATE (obj%submat_lis_ia)
IF (ALLOCATED(obj%submat_lis_ja)) DEALLOCATE (obj%submat_lis_ja)

obj%submat_is = 0
obj%submat_ie = 0

CALL obj%MatrixField_%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                               Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
