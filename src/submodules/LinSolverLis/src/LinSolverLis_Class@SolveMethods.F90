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

SUBMODULE(LinSolverLis_Class) SolveMethods
IMPLICIT NONE

#include "lisf.h"

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: &
  modName = "LinSolverLis_Class@SolveMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Solve
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Solve()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ierr
CLASS(AbstractMatrixField_), POINTER :: amat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated()
CALL AssertError1(isok, myName, &
                  'LinSolverLis_::obj is not initiated, initiate first!')
#endif

#ifdef DEBUG_VER
CALL lis_vector_is_null(sol%lis_ptr, ierr)
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
isok = sol%IsInitiated()
CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::sol not initiated')
#endif

#ifdef DEBUG_VER
isok = ierr .NE. LIS_TRUE
CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::sol not initiated')
#endif

#ifdef DEBUG_VER
isok = rhs%IsInitiated()
CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::rhs not initiated')
#endif

#ifdef DEBUG_VER
CALL lis_vector_is_null(rhs%lis_ptr, ierr)
isok = ierr .NE. LIS_TRUE

CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::rhs not initiated')
#endif

amat => obj%GetMatrixPointer()

#ifdef DEBUG_VER
isok = ASSOCIATED(amat)
CALL AssertError1(isok, myname, &
                  'LinSolverLis_::obj%amat is not ASSOCIATED')
#endif

CALL lis_solve(amat%lis_ptr, rhs%lis_ptr, sol%lis_ptr, obj%lis_solver, ierr)

#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Solve

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SolveMethods
