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

SUBMODULE(AbstractStfemAlgorithm1_Class) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE Display_Method, ONLY: Display
USE Lapack_Method, ONLY: GetInvMat
USE MassMatrix_Method, ONLY: MassMatrix_
USE ProductUtility, ONLY: OuterProd_
USE ReallocateUtility, ONLY: Reallocate
USE StringUtility, ONLY: UpperCase

#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "AbstractStfemAlgorithm1_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                IsInitiated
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
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nnt, nips, ii, jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isInit = math%no
IF (PRESENT(scalingOpt)) obj%scalingOpt = UpperCase(scalingOpt)

#ifdef DEBUG_VER
SELECT CASE (obj%scalingOpt)
CASE ("K", "I", "M")
CASE DEFAULT
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: unknown scalingOpt "'// &
                    obj%scalingOpt//'", it should be "M", "K" or "I"')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END SELECT
#endif

obj%dt = facetElemsd%coord(1, 2) - facetElemsd%coord(1, 1)

#ifdef DEBUG_VER
isok = obj%dt .GT. math%zero
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[CONFIG ERROR] :: dt = '//ToString(obj%dt)// &
                    ' is not positive; facetElemsd%coord must hold '// &
                    'the global times tn and tn+1')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nnt = elemsd%nns
nips = elemsd%nips
obj%nrow = nnt
obj%ncol = nnt
CALL obj%AllocateData(nnt=nnt)

obj%nips = nips
CALL Reallocate(obj%disQP, nnt + math%two_i, nips)
CALL Reallocate(obj%velQP, nnt + math%two_i, nips)
CALL Reallocate(obj%testQP, nnt, nips)
obj%disQP = math%zero
obj%velQP = math%zero
obj%testQP = math%zero

! kt = (T, T)_In
obj%kt = math%zero
CALL MassMatrix_(N=elemsd%N, M=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
                 thickness=elemsd%thickness, nips=nips, nns1=nnt, &
                 nns2=nnt, ans=obj%kt, nrow=ii, ncol=jj)

! mt = (T, dT/dt)_In + b x b, b = T(tn+)
obj%mt = math%zero
CALL MassMatrix_(N=elemsd%N, M=elemsd%dNdXt(:, 1, :), &
                 js=elemsd%js, ws=elemsd%ws, thickness=elemsd%thickness, &
                 nips=nips, nns1=nnt, nns2=nnt, ans=obj%mt, nrow=ii, &
                 ncol=jj)
CALL OuterProd_(a=facetElemsd%N(1:nnt, 1), b=facetElemsd%N(1:nnt, 1), &
                ans=obj%mt, nrow=ii, ncol=jj, scale=math%one, &
                anscoeff=math%one)

CALL GetInvMat(A=obj%kt, invA=obj%kt_inv)
CALL GetInvMat(A=obj%mt, invA=obj%mt_inv)

obj%isInit = math%yes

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

CALL Reallocate(obj%rhs_m_u1_zero, nnt)
CALL Reallocate(obj%rhs_k_u1_zero, nnt)
CALL Reallocate(obj%initialGuess_zero, nnt + math%two_i)
CALL Reallocate(obj%jumpDis_zero, nnt + math%two_i)
CALL Reallocate(obj%dis_zero, nnt + math%two_i)
CALL Reallocate(obj%vel_zero, nnt + math%two_i)

CALL Reallocate(obj%rhs_m_u1, nnt)
CALL Reallocate(obj%rhs_k_u1, nnt)
CALL Reallocate(obj%stvel_u0, nnt)
CALL Reallocate(obj%stdisp_u0, nnt)
CALL Reallocate(obj%initialGuess, nnt + math%two_i)
CALL Reallocate(obj%jumpDis, nnt + math%two_i)
CALL Reallocate(obj%dis, nnt + math%two_i)
CALL Reallocate(obj%vel, nnt + math%two_i)

CALL Reallocate(obj%massMatCoeff, nnt, nnt)
CALL Reallocate(obj%stiffMatCoeff, nnt, nnt)
CALL Reallocate(obj%forceCoeff, nnt, nnt)
CALL Reallocate(obj%stvel_sol, nnt, nnt)
CALL Reallocate(obj%stdisp_sol, nnt, nnt)
CALL Reallocate(obj%kt, nnt, nnt)
CALL Reallocate(obj%mt, nnt, nnt)
CALL Reallocate(obj%kt_inv, nnt, nnt)
CALL Reallocate(obj%mt_inv, nnt, nnt)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AllocateData

!----------------------------------------------------------------------------
!                                                                   SetTestQP
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTestQP
INTEGER(I4B) :: nnt, ii
REAL(DFP) :: w

nnt = obj%nrow
DO ii = 1, obj%nips
  w = elemsd%ws(ii) * elemsd%js(ii) * elemsd%thickness(ii)
  obj%testQP(1:nnt, ii) = MATMUL(obj%forceCoeff(1:nnt, 1:nnt), &
                                 elemsd%N(1:nnt, ii)) * w
END DO
END PROCEDURE obj_SetTestQP

!----------------------------------------------------------------------------
!                                                                   MakeZeros
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MakeZeros
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_MakeZeros()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%rhs_m_u1_zero = obj%rhs_m_u1.approxeq.math%zero
obj%rhs_k_u1_zero = obj%rhs_k_u1.approxeq.math%zero
obj%initialGuess_zero = obj%initialGuess.approxeq.math%zero
obj%jumpDis_zero = obj%jumpDis.approxeq.math%zero
obj%dis_zero = obj%dis.approxeq.math%zero
obj%vel_zero = obj%vel.approxeq.math%zero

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

obj%scalingOpt = "M"
obj%isInit = math%no
obj%nrow = math%zero_i
obj%ncol = math%zero_i
obj%dt = math%zero
obj%nips = math%zero_i

IF (ALLOCATED(obj%rhs_m_u1_zero)) DEALLOCATE (obj%rhs_m_u1_zero)
IF (ALLOCATED(obj%rhs_k_u1_zero)) DEALLOCATE (obj%rhs_k_u1_zero)
IF (ALLOCATED(obj%initialGuess_zero)) DEALLOCATE (obj%initialGuess_zero)
IF (ALLOCATED(obj%jumpDis_zero)) DEALLOCATE (obj%jumpDis_zero)
IF (ALLOCATED(obj%dis_zero)) DEALLOCATE (obj%dis_zero)
IF (ALLOCATED(obj%vel_zero)) DEALLOCATE (obj%vel_zero)

IF (ALLOCATED(obj%rhs_m_u1)) DEALLOCATE (obj%rhs_m_u1)
IF (ALLOCATED(obj%rhs_k_u1)) DEALLOCATE (obj%rhs_k_u1)
IF (ALLOCATED(obj%initialGuess)) DEALLOCATE (obj%initialGuess)
IF (ALLOCATED(obj%jumpDis)) DEALLOCATE (obj%jumpDis)
IF (ALLOCATED(obj%dis)) DEALLOCATE (obj%dis)
IF (ALLOCATED(obj%vel)) DEALLOCATE (obj%vel)
IF (ALLOCATED(obj%stvel_u0)) DEALLOCATE (obj%stvel_u0)
IF (ALLOCATED(obj%stdisp_u0)) DEALLOCATE (obj%stdisp_u0)

IF (ALLOCATED(obj%massMatCoeff)) DEALLOCATE (obj%massMatCoeff)
IF (ALLOCATED(obj%stiffMatCoeff)) DEALLOCATE (obj%stiffMatCoeff)
IF (ALLOCATED(obj%forceCoeff)) DEALLOCATE (obj%forceCoeff)
IF (ALLOCATED(obj%stvel_sol)) DEALLOCATE (obj%stvel_sol)
IF (ALLOCATED(obj%stdisp_sol)) DEALLOCATE (obj%stdisp_sol)
IF (ALLOCATED(obj%kt)) DEALLOCATE (obj%kt)
IF (ALLOCATED(obj%mt)) DEALLOCATE (obj%mt)
IF (ALLOCATED(obj%kt_inv)) DEALLOCATE (obj%kt_inv)
IF (ALLOCATED(obj%mt_inv)) DEALLOCATE (obj%mt_inv)

IF (ALLOCATED(obj%disQP)) DEALLOCATE (obj%disQP)
IF (ALLOCATED(obj%velQP)) DEALLOCATE (obj%velQP)
IF (ALLOCATED(obj%testQP)) DEALLOCATE (obj%testQP)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

INTEGER(I4B) :: nns

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Display(msg, unitno=unitno)
CALL Display(obj%isInit, "isInit: ", unitno=unitno)

IF (.NOT. obj%isInit) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL Display(obj%scalingOpt, "scalingOpt: ", unitno=unitno)
CALL Display(obj%dt, "dt: ", unitno=unitno)
CALL Display(obj%nrow, "nrow: ", unitno=unitno)
CALL Display(obj%ncol, "ncol: ", unitno=unitno)
CALL Display(obj%nips, "nips: ", unitno=unitno)

nns = obj%nrow

CALL Display(obj%initialGuess(1:nns + 2), "initialGuess: ", &
             unitno=unitno, advance="NO")
CALL Display(obj%initialGuess_zero(1:nns + 2), "initialGuess_zero: ", &
             unitno=unitno)

CALL Display(obj%jumpDis(1:nns + 2), "jumpDis: ", unitno=unitno, &
             advance="NO")
CALL Display(obj%jumpDis_zero(1:nns + 2), "jumpDis_zero: ", unitno=unitno)

CALL Display(obj%dis(1:nns + 2), "dis: ", unitno=unitno, advance="NO")
CALL Display(obj%dis_zero(1:nns + 2), "dis_zero: ", unitno=unitno)

CALL Display(obj%vel(1:nns + 2), "vel: ", unitno=unitno, advance="NO")
CALL Display(obj%vel_zero(1:nns + 2), "vel_zero: ", unitno=unitno)

CALL Display(obj%massMatCoeff(1:nns, 1:nns), "massMatCoeff: ", &
             unitno=unitno)
CALL Display(obj%stiffMatCoeff(1:nns, 1:nns), "stiffMatCoeff: ", &
             unitno=unitno)
CALL Display(obj%forceCoeff(1:nns, 1:nns), "forceCoeff: ", &
             unitno=unitno)

CALL Display(obj%rhs_m_u1(1:nns), "rhs_m_u1: ", unitno=unitno, advance="NO")
CALL Display(obj%rhs_m_u1_zero(1:nns), "rhs_m_u1_zero: ", unitno=unitno)

CALL Display(obj%rhs_k_u1(1:nns), "rhs_k_u1: ", unitno=unitno, advance="NO")
CALL Display(obj%rhs_k_u1_zero(1:nns), "rhs_k_u1_zero: ", unitno=unitno)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
