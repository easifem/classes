! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(TDGAlgorithm1_Class) ConstructorMethods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE BaseType, ONLY: math => TypeMathOpt
USE MassMatrix_Method, ONLY: MassMatrix_
USE ProductUtility, ONLY: OuterProd_
USE ReallocateUtility, ONLY: Reallocate

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TDGAlgorithm1_Class()"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 IsInitiated
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInitiated
ans = obj%isInit
END PROCEDURE obj_IsInitiated

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

INTEGER(I4B) :: i1, i2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

obj%isInit = .TRUE.

obj%name = "TDG1"
obj%nrow = elemsd%nns
obj%ncol = obj%nrow
CALL obj%AllocateData(nnt=obj%nrow)
CALL MassMatrix_(test=elemsd, trial=elemsd, ans=obj%kt, nrow=obj%nrow, &
                 ncol=obj%ncol)

CALL MassMatrix_(N=elemsd%N, M=elemsd%dNdXt(:, 1, :), &
                 js=elemsd%js, ws=elemsd%ws, thickness=elemsd%thickness, &
                 nips=elemsd%nips, nns1=elemsd%nns, nns2=elemsd%nns, &
                 ans=obj%mt, nrow=obj%nrow, ncol=obj%ncol)

CALL OuterProd_(a=facetElemsd%N(1:obj%nrow, 1), &
                b=facetElemsd%N(1:obj%nrow, 1), &
                ans=obj%mt, nrow=i1, ncol=i2, scale=math%one, &
                anscoeff=math%one)

DO i1 = 1, obj%nrow
  obj%dis(i1 + 2) = facetElemsd%N(i1, 2)
  obj%vel(i1 + 2) = facetElemsd%dNdXt(i1, 1, 2)
  obj%rhs_m_u1(i1) = facetElemsd%N(i1, 1)
END DO

! the guess of every nodal value is u0
obj%initialGuess(1) = math%one

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                               AllocateData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AllocateData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AllocateData()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Reallocate(obj%initialGuess, nnt + 2)
CALL Reallocate(obj%dis, nnt + 2)
CALL Reallocate(obj%vel, nnt + 2)

CALL Reallocate(obj%initialGuess_zero, nnt + 2)
CALL Reallocate(obj%dis_zero, nnt + 2)
CALL Reallocate(obj%vel_zero, nnt + 2)

CALL Reallocate(obj%mt, nnt, nnt)
CALL Reallocate(obj%kt, nnt, nnt)

CALL Reallocate(obj%rhs_m_u1, nnt)
CALL Reallocate(obj%rhs_m_v1, nnt)
CALL Reallocate(obj%rhs_k_u1, nnt)
CALL Reallocate(obj%rhs_k_v1, nnt)

CALL Reallocate(obj%rhs_m_u1_zero, nnt)
CALL Reallocate(obj%rhs_m_v1_zero, nnt)
CALL Reallocate(obj%rhs_k_u1_zero, nnt)
CALL Reallocate(obj%rhs_k_v1_zero, nnt)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AllocateData

!----------------------------------------------------------------------------
!                                                                   MakeZeros
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MakeZeros
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_MakeZeros()"
#endif

REAL(DFP), PARAMETER :: myzero = 0.0_DFP

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%initialGuess_zero = obj%initialGuess.approxeq.myzero
obj%dis_zero = obj%dis.approxeq.myzero
obj%vel_zero = obj%vel.approxeq.myzero
obj%rhs_m_u1_zero = obj%rhs_m_u1.approxeq.myzero
obj%rhs_m_v1_zero = obj%rhs_m_v1.approxeq.myzero
obj%rhs_k_u1_zero = obj%rhs_k_u1.approxeq.myzero
obj%rhs_k_v1_zero = obj%rhs_k_v1.approxeq.myzero

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_MakeZeros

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

obj%isInit = .FALSE.

obj%name = "TDG1"
obj%nrow = 0_I4B
obj%ncol = 0_I4B

IF (ALLOCATED(obj%initialGuess)) DEALLOCATE (obj%initialGuess)
IF (ALLOCATED(obj%initialGuess_zero)) DEALLOCATE (obj%initialGuess_zero)
IF (ALLOCATED(obj%dis)) DEALLOCATE (obj%dis)
IF (ALLOCATED(obj%dis_zero)) DEALLOCATE (obj%dis_zero)
IF (ALLOCATED(obj%vel)) DEALLOCATE (obj%vel)
IF (ALLOCATED(obj%vel_zero)) DEALLOCATE (obj%vel_zero)
IF (ALLOCATED(obj%mt)) DEALLOCATE (obj%mt)
IF (ALLOCATED(obj%kt)) DEALLOCATE (obj%kt)
IF (ALLOCATED(obj%rhs_m_u1)) DEALLOCATE (obj%rhs_m_u1)
IF (ALLOCATED(obj%rhs_m_v1)) DEALLOCATE (obj%rhs_m_v1)
IF (ALLOCATED(obj%rhs_k_u1)) DEALLOCATE (obj%rhs_k_u1)
IF (ALLOCATED(obj%rhs_k_v1)) DEALLOCATE (obj%rhs_k_v1)
IF (ALLOCATED(obj%rhs_m_u1_zero)) DEALLOCATE (obj%rhs_m_u1_zero)
IF (ALLOCATED(obj%rhs_m_v1_zero)) DEALLOCATE (obj%rhs_m_v1_zero)
IF (ALLOCATED(obj%rhs_k_u1_zero)) DEALLOCATE (obj%rhs_k_u1_zero)
IF (ALLOCATED(obj%rhs_k_v1_zero)) DEALLOCATE (obj%rhs_k_v1_zero)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
