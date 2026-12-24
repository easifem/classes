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

SUBMODULE(UStfemAlgorithm1_Class) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: LGT

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "UStfemAlgorithm1_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

INTEGER(I4B) :: nnt

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! scalingOpt, nrow, ncol, dt, the arrays, kt, mt and their inverses
CALL obj%AbstractStfemAlgorithm1_%Initiate( &
  elemsd=elemsd, facetElemsd=facetElemsd, scalingOpt=scalingOpt)

#ifdef DEBUG_VER
IF (.NOT. obj%IsInitiated()) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nnt = obj%nrow

! S (mt x M + kt x K) U = S F_st + S b x (M u0), with forceCoeff = S
SELECT CASE (obj%scalingOpt)
CASE ("K")
  obj%forceCoeff = obj%kt_inv
  obj%massMatCoeff = MATMUL(obj%kt_inv, obj%mt)
  CALL SetIdentity(obj%stiffMatCoeff, nnt)
CASE ("I")
  CALL SetIdentity(obj%forceCoeff, nnt)
  obj%massMatCoeff = obj%mt
  obj%stiffMatCoeff = obj%kt
CASE DEFAULT
  ! "M"
  obj%forceCoeff = obj%mt_inv
  CALL SetIdentity(obj%massMatCoeff, nnt)
  obj%stiffMatCoeff = MATMUL(obj%mt_inv, obj%kt)
END SELECT

obj%rhs_m_u1 = MATMUL(obj%forceCoeff, facetElemsd%N(1:nnt, 1))
obj%rhs_k_u1 = math%zero

CALL MakeUpdateCoeffs(obj=obj, facetElemsd=facetElemsd, nnt=nnt)
CALL GetQPCoeffs(obj=obj, elemsd=elemsd, facetElemsd=facetElemsd, nnt=nnt)
CALL obj%SetTestQP(elemsd=elemsd)

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 SetIdentity
!----------------------------------------------------------------------------

! Sets the first n rows and columns of mat to the identity matrix
SUBROUTINE SetIdentity(mat, n)
  REAL(DFP), INTENT(INOUT) :: mat(:, :)
  INTEGER(I4B), INTENT(IN) :: n

  INTEGER(I4B) :: ii

  mat(1:n, 1:n) = math%zero
  DO ii = 1, n
    mat(ii, ii) = math%one
  END DO
END SUBROUTINE SetIdentity

!----------------------------------------------------------------------------
!                                                           MakeUpdateCoeffs
!----------------------------------------------------------------------------

! Update coefficients for x = [u0, v0, U]. They do not depend on
! scalingOpt. The rate in the element is V = kt_inv (mt U - b u0).
SUBROUTINE MakeUpdateCoeffs(obj, facetElemsd, nnt)
  TYPE(UStfemAlgorithm1_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
  INTEGER(I4B), INTENT(IN) :: nnt

  REAL(DFP) :: ktInvB(nnt)

  ktInvB = MATMUL(obj%kt_inv, facetElemsd%N(1:nnt, 1))

  ! nodal value and rate in the time basis
  CALL SetIdentity(obj%stdisp_sol, nnt)
  obj%stdisp_u0 = math%zero
  obj%stvel_sol = MATMUL(obj%kt_inv, obj%mt)
  obj%stvel_u0 = -ktInvB

  ! u(tn+1) = e . U
  obj%dis(1:2) = math%zero
  obj%dis(3:nnt + 2) = facetElemsd%N(1:nnt, 2)

  ! v(tn+1) = e . kt_inv (mt U - b u0)
  obj%vel(1) = -DOT_PRODUCT(facetElemsd%N(1:nnt, 2), ktInvB)
  obj%vel(2) = math%zero
  obj%vel(3:nnt + 2) = MATMUL(facetElemsd%N(1:nnt, 2), obj%stvel_sol)

  ! u(tn+) - u0 = b . U - u0
  obj%jumpDis(1) = -math%one
  obj%jumpDis(2) = math%zero
  obj%jumpDis(3:nnt + 2) = facetElemsd%N(1:nnt, 1)

  ! every entry of U starts at u0
  obj%initialGuess(1:nnt + 2) = math%zero
  obj%initialGuess(1) = math%one
END SUBROUTINE MakeUpdateCoeffs

!----------------------------------------------------------------------------
!                                                                 GetQPCoeffs
!----------------------------------------------------------------------------

! disQP and velQP at the time quadrature points:
! u(t_q) = T_q . U and v(t_q) = T_q . kt_inv (mt U - b u0).
SUBROUTINE GetQPCoeffs(obj, elemsd, facetElemsd, nnt)
  TYPE(UStfemAlgorithm1_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
  INTEGER(I4B), INTENT(IN) :: nnt

  REAL(DFP) :: ktInvB(nnt)
  INTEGER(I4B) :: ii

  ktInvB = MATMUL(obj%kt_inv, facetElemsd%N(1:nnt, 1))

  obj%disQP = math%zero
  obj%velQP = math%zero
  DO ii = 1, obj%nips
    obj%disQP(3:nnt + 2, ii) = elemsd%N(1:nnt, ii)
    obj%velQP(1, ii) = -DOT_PRODUCT(elemsd%N(1:nnt, ii), ktInvB)
    obj%velQP(3:nnt + 2, ii) = MATMUL(elemsd%N(1:nnt, ii), obj%stvel_sol)
  END DO
END SUBROUTINE GetQPCoeffs

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
