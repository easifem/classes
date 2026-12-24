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

SUBMODULE(VStfemAlgorithm1_Class) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: LGT

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "VStfemAlgorithm1_Class@Methods.F90"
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

CALL MakeMatCoeffs(obj=obj, facetElemsd=facetElemsd, nnt=nnt)
CALL MakeUpdateCoeffs(obj=obj, facetElemsd=facetElemsd, nnt=nnt)
CALL GetQPCoeffs(obj=obj, elemsd=elemsd, nnt=nnt)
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
!                                                              MakeMatCoeffs
!----------------------------------------------------------------------------

! S (kt x M + kt mt_inv kt x K) V = S F_st - S kt mt_inv b x (K u0),
! with forceCoeff = S
SUBROUTINE MakeMatCoeffs(obj, facetElemsd, nnt)
  TYPE(VStfemAlgorithm1_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
  INTEGER(I4B), INTENT(IN) :: nnt

  REAL(DFP) :: mtInvKt(nnt, nnt), mtInvB(nnt)

  mtInvKt = MATMUL(obj%mt_inv, obj%kt)
  mtInvB = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))

  SELECT CASE (obj%scalingOpt)
  CASE ("K")
    ! S = kt_inv mt kt_inv
    obj%massMatCoeff = MATMUL(obj%kt_inv, obj%mt)
    obj%forceCoeff = MATMUL(obj%massMatCoeff, obj%kt_inv)
    CALL SetIdentity(obj%stiffMatCoeff, nnt)
    obj%rhs_k_u1 = -MATMUL(obj%kt_inv, facetElemsd%N(1:nnt, 1))
  CASE ("I")
    CALL SetIdentity(obj%forceCoeff, nnt)
    obj%massMatCoeff = obj%kt
    obj%stiffMatCoeff = MATMUL(obj%kt, mtInvKt)
    obj%rhs_k_u1 = -MATMUL(obj%kt, mtInvB)
  CASE DEFAULT
    ! "M", S = kt_inv
    obj%forceCoeff = obj%kt_inv
    CALL SetIdentity(obj%massMatCoeff, nnt)
    obj%stiffMatCoeff = mtInvKt
    obj%rhs_k_u1 = -mtInvB
  END SELECT

  obj%rhs_m_u1 = math%zero
END SUBROUTINE MakeMatCoeffs

!----------------------------------------------------------------------------
!                                                           MakeUpdateCoeffs
!----------------------------------------------------------------------------

! Update coefficients for x = [u0, v0, V]. They do not depend on
! scalingOpt. The value in the element is U = mt_inv (kt V + b u0).
SUBROUTINE MakeUpdateCoeffs(obj, facetElemsd, nnt)
  TYPE(VStfemAlgorithm1_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
  INTEGER(I4B), INTENT(IN) :: nnt

  ! nodal value and rate in the time basis
  obj%stdisp_sol = MATMUL(obj%mt_inv, obj%kt)
  obj%stdisp_u0 = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))
  CALL SetIdentity(obj%stvel_sol, nnt)
  obj%stvel_u0 = math%zero

  ! u(tn+1) = e . mt_inv (kt V + b u0)
  obj%dis(1) = DOT_PRODUCT(facetElemsd%N(1:nnt, 2), obj%stdisp_u0)
  obj%dis(2) = math%zero
  obj%dis(3:nnt + 2) = MATMUL(facetElemsd%N(1:nnt, 2), obj%stdisp_sol)

  ! v(tn+1) = e . V
  obj%vel(1:2) = math%zero
  obj%vel(3:nnt + 2) = facetElemsd%N(1:nnt, 2)

  ! u(tn+) - u0 = b . mt_inv (kt V + b u0) - u0
  obj%jumpDis(1) = DOT_PRODUCT(facetElemsd%N(1:nnt, 1), obj%stdisp_u0) &
                   - math%one
  obj%jumpDis(2) = math%zero
  obj%jumpDis(3:nnt + 2) = MATMUL(facetElemsd%N(1:nnt, 1), obj%stdisp_sol)

  ! every entry of V starts at v0
  obj%initialGuess(1:nnt + 2) = math%zero
  obj%initialGuess(2) = math%one
END SUBROUTINE MakeUpdateCoeffs

!----------------------------------------------------------------------------
!                                                                 GetQPCoeffs
!----------------------------------------------------------------------------

! disQP and velQP at the time quadrature points:
! u(t_q) = T_q . mt_inv (kt V + b u0) and v(t_q) = T_q . V.
! MakeUpdateCoeffs must run first: it sets stdisp_u0 and stdisp_sol.
SUBROUTINE GetQPCoeffs(obj, elemsd, nnt)
  TYPE(VStfemAlgorithm1_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd
  INTEGER(I4B), INTENT(IN) :: nnt

  INTEGER(I4B) :: ii

  obj%disQP = math%zero
  obj%velQP = math%zero
  DO ii = 1, obj%nips
    obj%disQP(1, ii) = DOT_PRODUCT(elemsd%N(1:nnt, ii), obj%stdisp_u0)
    obj%disQP(3:nnt + 2, ii) = MATMUL(elemsd%N(1:nnt, ii), obj%stdisp_sol)
    obj%velQP(3:nnt + 2, ii) = elemsd%N(1:nnt, ii)
  END DO
END SUBROUTINE GetQPCoeffs

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
