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
! summary: Matrix vector multiplication methods of BlockMatrixFieldLis_

SUBMODULE(BlockMatrixFieldLis_Class) MatVecMethods
USE BaseType, ONLY: math => TypeMathOpt
USE InputUtility, ONLY: Input
IMPLICIT NONE

#include "lisf.h"

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BlockMatrixFieldLis_Class@MatVecMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Matvec
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Matvec2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Matvec2()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ierr
LOGICAL(LGT) :: isTranspose0
LOGICAL(LGT) :: addContribution0
REAL(DFP) :: scale0
INTEGER(INT64) :: temp_lis_ptr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL lis_vector_is_null(x%lis_ptr, ierr)
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
isok = x%isInitiated()
CALL AssertError1(isok, myName, &
                  "AbstractNodeField_::x is not initiated")
#endif

#ifdef DEBUG_VER
CALL lis_vector_is_null(y%lis_ptr, ierr)
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
isok = y%isInitiated()
CALL AssertError1(isok, myName, &
                  "AbstractNodeField_::y is not initiated")
#endif

isTranspose0 = Input(option=isTranspose, default=math%no)
addContribution0 = Input(option=addContribution, default=math%no)
scale0 = Input(option=scale, default=math%one)

! lis_matvech assumes a square matrix: y = A^T x needs y with ncol
! entries, but LIS writes nrow entries
#ifdef DEBUG_VER
isok = .NOT. (obj%isRectangle .AND. isTranspose0)
CALL AssertError1(isok, myName, &
                  "isTranspose is not supported for a rectangle matrix")
#endif

IF (addContribution0) THEN
  CALL lis_vector_duplicate(y%lis_ptr, temp_lis_ptr, ierr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  IF (isTranspose0) THEN
    CALL lis_matvech(obj%lis_ptr, x%lis_ptr, temp_lis_ptr, ierr)

#ifdef DEBUG_VER
    CALL CHKERR(ierr)
#endif

  ELSE
    CALL lis_matvec(obj%lis_ptr, x%lis_ptr, temp_lis_ptr, ierr)

#ifdef DEBUG_VER
    CALL CHKERR(ierr)
#endif

  END IF

  CALL lis_vector_axpy(scale0, temp_lis_ptr, y%lis_ptr, ierr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

  CALL lis_vector_destroy(temp_lis_ptr, ierr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

IF (isTranspose0) THEN
  CALL lis_matvech(obj%lis_ptr, x%lis_ptr, y%lis_ptr, ierr)
ELSE
  CALL lis_matvec(obj%lis_ptr, x%lis_ptr, y%lis_ptr, ierr)
END IF

#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

! y = scale * op(A) x
IF (scale0 .NE. math%one) THEN
  CALL lis_vector_scale(scale0, y%lis_ptr, ierr)

#ifdef DEBUG_VER
  CALL CHKERR(ierr)
#endif

END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Matvec2

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE MatVecMethods
