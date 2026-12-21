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

SUBMODULE(VStfemAlgorithm2_Class) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: LGT
USE ReallocateUtility, ONLY: Reallocate

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "VStfemAlgorithm2_Class@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! scalingOpt, nrow, ncol, dt, the arrays, kt, mt and their inverses
CALL obj%AbstractStfemAlgorithm2_%Initiate( &
  elemsd=elemsd, facetElemsd=facetElemsd, scalingOpt=scalingOpt, fe=fe, &
  alpha=alpha)

#ifdef DEBUG_VER
IF (.NOT. obj%IsInitiated()) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

SELECT CASE (obj%scalingOpt)
CASE ("K")
  CALL InitiateVStfem_kt(obj=obj, facetElemsd=facetElemsd)
CASE ("I")
  CALL InitiateVStfem_It(obj=obj, facetElemsd=facetElemsd)
CASE DEFAULT
  ! "M"
  CALL InitiateVStfem_mt(obj=obj, facetElemsd=facetElemsd)
END SELECT

CALL GetQPCoeffs(obj=obj, elemsd=elemsd, facetElemsd=facetElemsd)
CALL GetNodalCoeffs(obj=obj, facetElemsd=facetElemsd)
CALL obj%SetTestQP(elemsd=elemsd)

CALL obj%MakeZeros()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 GetQPCoeffs
!----------------------------------------------------------------------------

! disQP and velQP at the time quadrature points. The unknowns sol are
! the nodal velocities: v(t_q) = T_q . sol. The displacement follows
! from the weak kinematic relation:
! u(t_q) = T_q . mt_inv (Tn u0 + kt sol).
SUBROUTINE GetQPCoeffs(obj, elemsd, facetElemsd)
  TYPE(VStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd

  REAL(DFP) :: temp(obj%nrow), mtInvKt(obj%nrow, obj%nrow)
  INTEGER(I4B) :: nnt, ii

  nnt = obj%nrow
  temp = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))
  mtInvKt = MATMUL(obj%mt_inv, obj%kt)

  obj%disQP = math%zero
  obj%velQP = math%zero
  DO ii = 1, obj%nips
    obj%disQP(1, ii) = DOT_PRODUCT(elemsd%N(1:nnt, ii), temp)
    obj%disQP(4:nnt + 3, ii) = MATMUL(elemsd%N(1:nnt, ii), mtInvKt)
    obj%velQP(4:nnt + 3, ii) = elemsd%N(1:nnt, ii)
  END DO
END SUBROUTINE GetQPCoeffs

!----------------------------------------------------------------------------
!                                                              GetNodalCoeffs
!----------------------------------------------------------------------------

! Coefficients of the velocity and displacement in the time basis:
! vNodal = sol, uNodal = mt_inv (Tn u0 + kt sol) from the weak
! kinematic relation. They do not depend on scalingOpt.
SUBROUTINE GetNodalCoeffs(obj, facetElemsd)
  TYPE(VStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd

  INTEGER(I4B) :: nnt, ii

  nnt = obj%nrow
  obj%stdisp_sol = MATMUL(obj%mt_inv, obj%kt)
  obj%stdisp_u0 = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))
  obj%stvel_sol = math%zero
  DO ii = 1, nnt
    obj%stvel_sol(ii, ii) = math%one
  END DO
  obj%stvel_u0 = math%zero
END SUBROUTINE GetNodalCoeffs

!----------------------------------------------------------------------------
!                                                          InitiateVStfem_It
!----------------------------------------------------------------------------

SUBROUTINE InitiateVStfem_It(obj, facetElemsd)
  CLASS(VStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateVStfem_It()"
#endif
  INTEGER(I4B) :: ii, nnt
  REAL(DFP), ALLOCATABLE :: tempVec(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  nnt = obj%nrow

  CALL Reallocate(tempVec, nnt)

  ! make kt_mt_inv
  obj%kt_mt_inv = MATMUL(obj%kt, obj%mt_inv)

  ! make forceCoeff
  obj%forceCoeff = math%zero
  DO ii = 1, nnt
    obj%forceCoeff(ii, ii) = math%one
  END DO

  ! make massMatCoeff:
  obj%massMatCoeff = obj%mt

  ! make dampMatCoeff
  obj%dampMatCoeff = obj%kt

  ! make stiffMatCoeff
  obj%stiffMatCoeff = MATMUL(obj%kt_mt_inv, obj%kt)

  ! make rhs coeff for mass matrix: coeff for MU0, MV0, MA0
  ! MV0
  obj%rhs_m_v1 = facetElemsd%N(1:nnt, 1)

  ! MU0
  obj%rhs_m_u1 = math%zero

  ! CU0
  obj%rhs_c_u1 = math%zero

  ! CV0
  obj%rhs_c_v1 = math%zero

  ! make rhs coeff for stiffness matrix: coeff for KU0, KV0, KA0
  ! KU0
  obj%rhs_k_u1 = math%minus_one * MATMUL(obj%kt_mt_inv, &
                                         facetElemsd%N(1:nnt, 1))

  ! KV0
  obj%rhs_k_v1(1:nnt) = math%zero

  !-----------------------------------------------------------------
  ! Updating solutions
  !-----------------------------------------------------------------

  CALL MakeUpdateCoeffs(obj=obj, facetElemsd=facetElemsd, nnt=nnt, &
                        tempVec=tempVec)

  !-----------------------------------------------------------------
  ! Deallocate data
  !-----------------------------------------------------------------

  DEALLOCATE (tempVec)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE InitiateVStfem_It

!----------------------------------------------------------------------------
!                                                           InitiateVStfem_kt
!----------------------------------------------------------------------------

SUBROUTINE InitiateVStfem_kt(obj, facetElemsd)
  CLASS(VStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateVStfem_kt()"
#endif
  INTEGER(I4B) :: ii, nnt
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: kt_inv_mt_kt_inv
  REAL(DFP), ALLOCATABLE :: tempVec(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  nnt = obj%nrow

  CALL Reallocate(kt_inv_mt_kt_inv, nnt, nnt)
  CALL Reallocate(tempVec, nnt)

  ! make kt_inv_mt
  obj%kt_inv_mt = MATMUL(obj%kt_inv, obj%mt)

  ! make kt_inv_mt_kt_inv
  kt_inv_mt_kt_inv = MATMUL(obj%kt_inv_mt, obj%kt_inv)

  ! make forceCoeff: the matrix that scales the equation
  obj%forceCoeff = kt_inv_mt_kt_inv

  ! make stiffMatCoeff
  obj%stiffMatCoeff = math%zero
  DO ii = 1, nnt
    obj%stiffMatCoeff(ii, ii) = math%one
  END DO

  ! make dampMatCoeff
  obj%dampMatCoeff = obj%kt_inv_mt

  ! make massMatCoeff: mt * kt_inv * mt
  obj%massMatCoeff = MATMUL(kt_inv_mt_kt_inv, obj%mt)

  ! make rhs coeff for mass matrix: coeff for MU0, MV0, MA0
  ! MV0
  obj%rhs_m_v1 = MATMUL(kt_inv_mt_kt_inv, facetElemsd%N(1:nnt, 1))

  ! MU0
  obj%rhs_m_u1 = math%zero

  ! make rhs coeff for damping matrix: coeff for CU0, CV0, CA0
  ! CU0
  obj%rhs_c_u1 = math%zero

  ! CV0
  obj%rhs_c_v1 = math%zero

  ! make rhs coeff for stiffness matrix: coeff for KU0, KV0, KA0
  ! KU0
  obj%rhs_k_u1 = math%minus_one * MATMUL(obj%kt_inv, facetElemsd%N(1:nnt, 1))

  ! KV0
  obj%rhs_k_v1(1:nnt) = math%zero

  !-----------------------------------------------------------------
  ! Updating solutions
  !-----------------------------------------------------------------

  CALL MakeUpdateCoeffs(obj=obj, facetElemsd=facetElemsd, nnt=nnt, &
                        tempVec=tempVec)

  !-----------------------------------------------------------------
  ! Deallocate data
  !-----------------------------------------------------------------

  DEALLOCATE (kt_inv_mt_kt_inv, tempVec)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE InitiateVStfem_kt

!----------------------------------------------------------------------------
!                                                          InitiateVStfem_mt
!----------------------------------------------------------------------------

SUBROUTINE InitiateVStfem_mt(obj, facetElemsd)
  CLASS(VStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "InitiateVStfem_mt()"
#endif
  INTEGER(I4B) :: ii, nnt
  REAL(DFP), ALLOCATABLE, DIMENSION(:, :) :: mt_inv_kt_mt_inv
  REAL(DFP), ALLOCATABLE :: tempVec(:)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  nnt = obj%nrow

  CALL Reallocate(mt_inv_kt_mt_inv, nnt, nnt)
  CALL Reallocate(tempVec, nnt)

  ! make mt_inv_kt
  obj%mt_inv_kt = MATMUL(obj%mt_inv, obj%kt)

  ! make mt_inv_kt_mt_inv
  mt_inv_kt_mt_inv = MATMUL(obj%mt_inv_kt, obj%mt_inv)

  ! forceCoeff
  obj%forceCoeff = obj%mt_inv

  ! make massMatCoeff
  obj%massMatCoeff = math%zero
  DO ii = 1, nnt
    obj%massMatCoeff(ii, ii) = math%one
  END DO

  ! make dampMatCoeff
  obj%dampMatCoeff = obj%mt_inv_kt

  ! make stiffMatCoeff:
  obj%stiffMatCoeff = MATMUL(mt_inv_kt_mt_inv, obj%kt)

  ! make rhs coeff for mass matrix: coeff for MU0, MV0, MA0
  ! MV0
  obj%rhs_m_v1 = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))

  ! MU0
  obj%rhs_m_u1 = math%zero

  ! make rhs coeff for damping matrix: coeff for CU0, CV0, CA0
  ! CU0
  obj%rhs_c_u1 = math%zero

  ! CV0
  obj%rhs_c_v1 = math%zero

  ! make rhs coeff for stiffness matrix: coeff for KU0, KV0, KA0
  ! KU0
  obj%rhs_k_u1 = math%minus_one * MATMUL(mt_inv_kt_mt_inv, &
                                         facetElemsd%N(1:nnt, 1))

  ! KV0
  obj%rhs_k_v1 = math%zero

  !-----------------------------------------------------------------
  ! Updating solutions
  !-----------------------------------------------------------------

  CALL MakeUpdateCoeffs(obj=obj, facetElemsd=facetElemsd, nnt=nnt, &
                        tempVec=tempVec)

  !-----------------------------------------------------------------
  ! Deallocate data
  !-----------------------------------------------------------------

  DEALLOCATE (mt_inv_kt_mt_inv, tempVec)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE InitiateVStfem_mt

!----------------------------------------------------------------------------
!                                                           MakeUpdateCoeffs
!----------------------------------------------------------------------------

SUBROUTINE MakeUpdateCoeffs(obj, facetElemsd, nnt, tempVec)
  TYPE(VStfemAlgorithm2_), INTENT(INOUT) :: obj
  TYPE(ElemShapeData_), INTENT(IN) :: facetElemsd
  INTEGER(I4B), INTENT(IN) :: nnt
  REAL(DFP), INTENT(INOUT) :: tempVec(:)

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MakeUpdateCoeffs()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! The unknowns sol are the nodal velocities. Entries 1, 2 and 3 of a
  ! coefficient vector multiply u0, v0 and a0; the others multiply sol.

  ! velocity at tn+1: Tn+1 . sol
  obj%vel(1:3) = math%zero
  obj%vel(4:3 + nnt) = facetElemsd%N(1:nnt, 2)

  ! displacement at tn+1: Tn+1 . mt_inv (Tn u0 + kt sol)
  ! coeff for u0: Tn+1 . mt_inv Tn
  tempVec = MATMUL(obj%mt_inv, facetElemsd%N(1:nnt, 1))
  obj%dis(1) = DOT_PRODUCT(tempVec, facetElemsd%N(1:nnt, 2))
  ! coeff for v0 and a0 are zero
  obj%dis(2:3) = math%zero
  ! coeff for sol: Tn+1 mt_inv kt
  tempVec = MATMUL(facetElemsd%N(1:nnt, 2), obj%mt_inv)
  obj%dis(4:nnt + 3) = MATMUL(tempVec, obj%kt)

  ! acceleration at tn+1: dT/dt(tn+1) . sol. It does not depend on u0,
  ! v0 and a0, so their coefficients are zero.
  obj%acc(1:3) = math%zero
  obj%acc(4:nnt + 3) = facetElemsd%dNdXt(1:nnt, 1, 2)

  ! jump of velocity at tn: v(tn+) - vn = Tn . sol - vn
  obj%jumpVel(1:nnt + 3) = math%zero
  obj%jumpVel(2) = -math%one
  obj%jumpVel(4:nnt + 3) = facetElemsd%N(1:nnt, 1)

  ! jump of displacement at tn: u(tn+) - un. As for dis, the
  ! displacement is T . mt_inv (Tn u0 + kt sol), here evaluated at tn
  tempVec = MATMUL(facetElemsd%N(1:nnt, 1), obj%mt_inv)
  obj%jumpDis(1:nnt + 3) = math%zero
  obj%jumpDis(1) = DOT_PRODUCT(tempVec, facetElemsd%N(1:nnt, 1)) &
                   - math%one
  obj%jumpDis(4:nnt + 3) = MATMUL(tempVec, obj%kt)

  ! initial guess of the nodal velocities: sol(i) = vn
  obj%initialGuess(1:nnt + 3) = math%zero
  obj%initialGuess(2) = math%one

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MakeUpdateCoeffs

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
