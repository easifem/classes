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
USE Display_Method, ONLY: ToString
USE lis, ONLY: lis_solve
USE lis, ONLY: lis_solver_get_iter
USE lis, ONLY: lis_solver_get_residualnorm
USE lis, ONLY: lis_solver_get_status
USE lis, ONLY: LIS_TRUE
USE lis, ONLY: lis_vector_is_null
IMPLICIT NONE

CHARACTER(*), PARAMETER :: &
  modName = "LinSolverLis_Class@SolveMethods.F90"

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Solve
CHARACTER(*), PARAMETER :: myName = "obj_Solve()"
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: info, iter, info0
REAL(DFP) :: normRes
CHARACTER(:), ALLOCATABLE :: msg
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
info = lis_vector_is_null(sol%lis_ptr)
#endif

#ifdef DEBUG_VER
isok = sol%IsInitiated()
CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::sol not initiated')
#endif

#ifdef DEBUG_VER
isok = info .NE. LIS_TRUE
CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::sol not initiated')
#endif

#ifdef DEBUG_VER
isok = rhs%IsInitiated()
CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::rhs not initiated')
#endif

#ifdef DEBUG_VER
info = lis_vector_is_null(rhs%lis_ptr)
isok = info .NE. LIS_TRUE

CALL AssertError1(isok, myname, &
                  'AbstractNodeField_::rhs not initiated')
#endif

amat => obj%GetMatrixPointer()

#ifdef DEBUG_VER
isok = ASSOCIATED(amat)
CALL AssertError1(isok, myname, &
                  'LinSolverLis_::obj%amat is not ASSOCIATED')
#endif

info = lis_solve(amat%lis_ptr, rhs%lis_ptr, sol%lis_ptr, obj%lis_solver)

! lis_solve returns 0 also when the method does not converge, the result of
! the method is in the status
IF (info .EQ. 0) THEN
  info0 = lis_solver_get_status(obj%lis_solver, info)
END IF

info0 = lis_solver_get_iter(obj%lis_solver, iter)
info0 = lis_solver_get_residualnorm(obj%lis_solver, normRes)
CALL obj%SetParam(ierr=info, iter=iter, normRes=normRes)

! a failure is an error, unless the caller asks for ierr
IF (PRESENT(ierr)) ierr = info

IF (info .NE. 0) THEN
  msg = modName//'::'//myName//' - LIS solver failed, ierr = '// &
        ToString(info)//', iter = '//ToString(iter)// &
        ', normRes = '//ToString(normRes)

  IF (.NOT. PRESENT(ierr)) THEN
    CALL e%RaiseError(msg)
#ifdef DEBUG_VER
  ELSE
    CALL e%RaiseWarning(msg)
#endif
  END IF
END IF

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
