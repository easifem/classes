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

SUBMODULE(Polynomial1D_Class) ConstructorMethods
USE AbstractFunction_Class, ONLY: AbstractFunction1DDeallocate
USE AppendUtility, ONLY: Expand
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE GlobalData, ONLY: MAX_CHUNK_SIZE
USE SortUtility, ONLY: QuickSort
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "Polynomial1D_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFunction1DDeallocate(obj)
IF (ALLOCATED(obj%degree)) DEALLOCATE (obj%degree)
IF (ALLOCATED(obj%coeff)) DEALLOCATE (obj%coeff)
IF (ALLOCATED(obj%x)) DEALLOCATE (obj%x)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Final
CALL obj%DEALLOCATE()
END PROCEDURE func_Final

!----------------------------------------------------------------------------
!                                                               Polynomial1D
!----------------------------------------------------------------------------

! This procedure is pure, so it cannot raise the [START] and [END] messages
MODULE PROCEDURE func_Polynomial1D1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Polynomial1D1()"
#endif
INTEGER(I4B) :: ii, tsize, n1, n2
REAL(DFP), ALLOCATABLE :: coeff0(:)
INTEGER(I4B), ALLOCATABLE :: degree0(:)

#ifdef DEBUG_VER
! A pure procedure cannot call e%RaiseError
IF (SIZE(coeff) .NE. SIZE(degree)) THEN
  ERROR STOP modName//'::'//myName//' - '// &
    '[INTERNAL ERROR] :: coeff and degree should have the same size'
END IF
#endif

ans%varname = TRIM(varname)

IF (SIZE(degree) .EQ. 0) THEN
  ! No terms: the zero polynomial
  degree0 = [0_I4B]
  coeff0 = [0.0_DFP]
ELSE
  degree0 = degree
  coeff0 = coeff
END IF

tsize = SIZE(degree0)
CALL QuickSort(degree0, coeff0, 1_I4B, tsize)

! Merge the terms with the same degree
ans%degree = [degree0(1)]
ans%coeff = [coeff0(1)]
n1 = 1
n2 = 1

DO ii = 2, tsize
  IF (degree0(ii) .NE. degree0(ii - 1)) THEN
    CALL Expand(vec=ans%degree, n=n1, chunk_size=MAX_CHUNK_SIZE, &
                val=degree0(ii))
    CALL Expand(vec=ans%coeff, n=n2, chunk_size=MAX_CHUNK_SIZE, &
                val=coeff0(ii))
  ELSE
    ans%coeff(n2) = ans%coeff(n2) + coeff0(ii)
  END IF
END DO

CALL Expand(vec=ans%degree, n=n1, chunk_size=MAX_CHUNK_SIZE, &
            finished=.TRUE.)
CALL Expand(vec=ans%coeff, n=n2, chunk_size=MAX_CHUNK_SIZE, &
            finished=.TRUE.)

tsize = SIZE(ans%degree)
ALLOCATE (ans%x(tsize))
DO ii = 1, tsize
  ans%x(ii) = Monomial1D(degree=ans%degree(ii), varname=varname)
END DO
END PROCEDURE func_Polynomial1D1

!----------------------------------------------------------------------------
!                                                       Polynomial1D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE func_Polynomial1D_Pointer1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "func_Polynomial1D_Pointer1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (Polynomial1D_ :: ans)

#ifdef DEBUG_VER
! Check here, because func_Polynomial1D1 can only stop the program
IF (SIZE(coeff) .NE. SIZE(degree)) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
            '[INTERNAL ERROR] :: coeff and degree should have the same size')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

ans = Polynomial1D(coeff=coeff, degree=degree, varname=varname)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE func_Polynomial1D_Pointer1

END SUBMODULE ConstructorMethods
