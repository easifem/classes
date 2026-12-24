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
! summary: Dirichlet boundary condition methods of BlockMatrixFieldLis_

SUBMODULE(BlockMatrixFieldLis_Class) DBCMethods
USE BaseType, ONLY: math => TypeMathOpt
USE InputUtility, ONLY: Input
USE lis, ONLY: CHKERR
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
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
                           "BlockMatrixFieldLis_Class@DBCMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            ApplyDirichletBC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ApplyDirichletBC1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ApplyDirichletBC1()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%BlockMatrixField_%ApplyDirichletBC(dbcPtrs=dbcPtrs)

! Without dbcPtrs the parent refills submat in place, so the LIS
! submatrix stays valid. With dbcPtrs the parent makes new arrays.
isok = PRESENT(dbcPtrs) .AND. obj%isSubmatInit
IF (isok) THEN
  CALL FreeLisMatrix(obj%submat_lis_ptr)
  CALL MakeLisMatrix( &
    mat=obj%submat, comm=obj%comm, local_n=obj%local_n, &
    global_n=obj%global_n, ia=obj%submat_lis_ia, ja=obj%submat_lis_ja, &
    lis_ptr=obj%submat_lis_ptr, is=obj%submat_is, ie=obj%submat_ie)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ApplyDirichletBC1

!----------------------------------------------------------------------------
!                                                       ApplyDirichletBCToRHS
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
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE DBCMethods
