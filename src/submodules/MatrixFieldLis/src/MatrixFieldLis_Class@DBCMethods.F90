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

SUBMODULE(MatrixFieldLis_Class) DBCMethods
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_GetNNZ => GetNNZ
USE InputUtility, ONLY: Input
USE lis, ONLY: CHKERR
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_assemble
USE lis, ONLY: lis_matrix_create
USE lis, ONLY: lis_matrix_destroy
USE lis, ONLY: lis_matrix_get_range
USE lis, ONLY: lis_matrix_is_null
USE lis, ONLY: lis_matrix_set_csr
USE lis, ONLY: lis_matrix_set_size
USE lis, ONLY: lis_matrix_unset
USE lis, ONLY: lis_matvec
USE lis, ONLY: lis_matvech
USE lis, ONLY: LIS_VECTOR
USE lis, ONLY: lis_vector_axpy
USE lis, ONLY: lis_vector_destroy
USE lis, ONLY: lis_vector_duplicate
USE lis, ONLY: lis_vector_scale
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "MatrixFieldLis_Class@DBCMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           ApplyDirichletBC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ApplyDirichletBC1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ApplyDirichletBC1()"
#endif

LOGICAL(LGT) :: isDBCPtrsPresent
INTEGER(I4B) :: ierr, submat_nnz

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%MatrixField_%ApplyDirichletBC(dbcPtrs=dbcPtrs)

IF (.NOT. obj%isSubmatInit) THEN

  ! no submatrix initialized, returning
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

isDBCPtrsPresent = PRESENT(dbcPtrs)
IF (.NOT. isDBCPtrsPresent) THEN

! dbcPtrs not present, there is not need to initiate submatrix, returning

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

! free the LIS submatrix of an earlier call; the parent has rebuilt
! submat with new arrays
IF (lis_matrix_is_null(obj%submat_lis_ptr) .EQ. LIS_FALSE) THEN
  ierr = lis_matrix_unset(obj%submat_lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_matrix_destroy(obj%submat_lis_ptr)
#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif
END IF

ierr = lis_matrix_create(obj%comm, obj%submat_lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_set_size(obj%submat_lis_ptr, obj%local_n, obj%global_n)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

submat_nnz = CSRMatrix_GetNNZ(obj%submat)
obj%submat_lis_ia = obj%submat%csr%ia - 1
obj%submat_lis_ja = obj%submat%csr%ja - 1

ierr = lis_matrix_set_csr(submat_nnz, obj%submat_lis_ia, obj%submat_lis_ja, &
                          obj%submat%a, obj%submat_lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_assemble(obj%submat_lis_ptr)

#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_matrix_get_range(obj%submat_lis_ptr, obj%submat_is, obj%submat_ie)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ApplyDirichletBC1

!----------------------------------------------------------------------------
!                                                       ApplyDBCToRHS
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ApplyDirichletBCToRHS
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ApplyDirichletBCToRHS()"
LOGICAL(LGT) :: isok
#endif

LOGICAL(LGT) :: addContribution0, isTranspose0
INTEGER(I4B) :: ierr
TYPE(LIS_VECTOR) :: temp_lis_ptr
REAL(DFP) :: scale0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isSubmatInit .AND. &
       (lis_matrix_is_null(obj%submat_lis_ptr) .EQ. LIS_FALSE)
CALL AssertError1(isok, myName, &
                  "The LIS submatrix is not initiated, call "// &
                  "ApplyDirichletBC first")
#endif

#ifdef DEBUG_VER
isok = x%IsInitiated()
CALL AssertError1(isok, myName, "AbstractNodeField_::x is not initiated")
#endif

#ifdef DEBUG_VER
isok = y%IsInitiated()
CALL AssertError1(isok, myName, "AbstractNodeField_::y is not initiated")
#endif

addContribution0 = Input(option=addContribution, default=math%no)
isTranspose0 = Input(option=isTranspose, default=math%no)
scale0 = Input(option=scale, default=math%one)

IF (addContribution0) THEN
  ! initiating temp_lis_ptr from y
  ierr = lis_vector_duplicate(y%lis_ptr, temp_lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ! temp = op(S) x
  CALL SubmatMatvec(temp_lis_ptr)

  ! y = y + scale * op(S) x
  ierr = lis_vector_axpy(scale0, temp_lis_ptr, y%lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  ierr = lis_vector_destroy(temp_lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

! y = scale * op(S) x
CALL SubmatMatvec(y%lis_ptr)

IF (scale0 .NE. math%one) THEN
  ierr = lis_vector_scale(scale0, y%lis_ptr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

! ans = op(S) x, where S is the LIS submatrix of the Dirichlet columns
SUBROUTINE SubmatMatvec(ans)
  TYPE(LIS_VECTOR), INTENT(INOUT) :: ans
  !! LIS vector of the result

  IF (isTranspose0) THEN
    ierr = lis_matvech(obj%submat_lis_ptr, x%lis_ptr, ans)
  ELSE
    ierr = lis_matvec(obj%submat_lis_ptr, x%lis_ptr, ans)
  END IF

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

END SUBROUTINE SubmatMatvec

END PROCEDURE obj_ApplyDirichletBCToRHS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE DBCMethods
