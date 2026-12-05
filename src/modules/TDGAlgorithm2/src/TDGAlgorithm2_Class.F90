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

MODULE TDGAlgorithm2_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: TDGAlgorithm2_

CHARACTER(*), PARAMETER :: modName = "TDGAlgorithm2_Class()"

INTEGER(I4B), PARAMETER :: MAX_ORDER_TIME = 20

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma
! date: 2025-12-12
! summary:  Velocity based time discontinuous Galerkin algorithm

TYPE :: TDGAlgorithm2_
  REAL(DFP) :: alpha = math%one
  !! user defined parameter

  LOGICAL(LGT) :: isInit = math%no
  !! Flag to check if the object is initiated

  CHARACTER(4) :: name = "TDG2"

  INTEGER(I4B) :: nrow = math%zero_i, ncol = math%zero_i
  !! Number of rows and columns in ct, mt, mtplus matrices

  REAL(DFP) :: initialGuess(MAX_ORDER_TIME + 4) = math%zero
  !! coefficient for initial guess of solution
  LOGICAL(LGT) :: initialGuess_zero(MAX_ORDER_TIME + 4) = math%yes

  REAL(DFP) :: jumpDis(MAX_ORDER_TIME + 4) = math%zero
  !! coefficient for computing jump of displacement
  !! jumpDisp = jumpDis(1)*Un+jumpDis(2)*Vn*dt +jumpDis(3)*An*dt^2 &
  !!          + jumpDis(4)*sol(1) + ...
  !! jumpDis(1) coefficient of displacement at time tn
  !! jumpDis(2) coefficient of velocity at time tn
  !! jumpDis(3) coefficient of acceleration at time tn
  !! jumpDis(4:MAX_ORDER_TIME+4) coefficient of solution dof at time
  !! t1, t2, ...
  LOGICAL(LGT) :: jumpDis_zero(MAX_ORDER_TIME + 4) = math%yes

  REAL(DFP) :: jumpVel(MAX_ORDER_TIME + 4) = math%zero
  !! coefficient for computing jump of displacement
  !! jumpVelp = jumpVel(1)*Un+jumpVel(2)*Vn*dt +jumpVel(3)*An*dt^2 &
  !!          + jumpVel(4)*sol(1) + ...
  !! jumpVel(1) coefficient of displacement at time tn
  !! jumpVel(2) coefficient of velocity at time tn
  !! jumpVel(3) coefficient of acceleration at time tn
  !! jumpVel(4:MAX_ORDER_TIME+4) coefficient of solution dof at time
  !! t1, t2, ...
  LOGICAL(LGT) :: jumpVel_zero(MAX_ORDER_TIME + 4) = math%yes

  REAL(DFP) :: dis(MAX_ORDER_TIME + 4) = math%zero
  !! dis coefficient for displacement update
  !! displacement = dis(1)*Un+dis(2)*Vn*dt +dis(3)*An*dt^2 &
  !!              + dis(4)*sol(1) * dt + ...
  !! dis(1) coefficient of displacement at time tn
  !! dis(2) coefficient of velocity at time tn
  !! dis(3) coefficient of acceleration at time tn
  !! dis(4:MAX_ORDER_TIME+4) coefficient of solution dof at time t1, t2, ...
  LOGICAL(LGT) :: dis_zero(MAX_ORDER_TIME + 4) = math%yes

  REAL(DFP) :: vel(MAX_ORDER_TIME + 4) = math%zero
  !! vel coefficient for velocity update
  !! velocity = vel(1)*Un / dt + vel(2) * Vn  + vel(3)*An *dt &
  !!          + vel(4) * sol(1) + ...
  !! vel(1) coefficient of displacement at time tn
  !! vel(2) coefficient of velocity at time tn
  !! vel(3) coefficient of acceleration at time tn
  !! vel(4:MAX_ORDER_TIME+4) coefficient of solution dof at time t1, t2, ...
  LOGICAL(LGT) :: vel_zero(MAX_ORDER_TIME + 4) = math%yes

  REAL(DFP) :: acc(MAX_ORDER_TIME + 4) = math%zero
  !! acc coefficient for acceleration update
  !! acceleration = (1)*Un / dt^2 + acc(2) * Vn^2  + acc(3) * An &
  !!              + acc(4) * sol(1) / dt + ...
  !! acc(1) coefficient of displacement at time tn
  !! acc(2) coefficient of velocity at time tn
  !! acc(3) coefficient of acceleration at time tn
  !! acc(4:MAX_ORDER_TIME+4) coefficient of solution dof at time t1, t2, ...
  LOGICAL(LGT) :: acc_zero(MAX_ORDER_TIME + 4) = math%yes

  REAL(DFP) :: mt(MAX_ORDER_TIME + 1, MAX_ORDER_TIME + 1) = math%zero
  !! coefficient for mass matrix M
  !! This is equivalent to temporal convective matrix +
  !! jump contribution (mtplus)

  REAL(DFP) :: ct(MAX_ORDER_TIME + 1, MAX_ORDER_TIME + 1) = math%zero
  !! coefficient for damping matrix C*dt
  !! This is equivalent to temporal mass matrix

  REAL(DFP) :: kt(MAX_ORDER_TIME + 1, MAX_ORDER_TIME + 1) = math%zero
  !! coefficient for stiffness matrix K * dt^2
  !! This is equivalent to T^t*\tilde{T}
  !! \tilde{T} is displacement-velocity function derived from
  !! the kinematical condition \dot{u}=v

  REAL(DFP) :: bt(MAX_ORDER_TIME + 1, 2 * MAX_ORDER_TIME + 2) = math%zero
  !! sub matrix used to derive kt

  REAL(DFP) :: bt_left(MAX_ORDER_TIME + 1) = math%zero
  !! bt at tn
  REAL(DFP) :: bt_right(MAX_ORDER_TIME + 1) = math%zero
  !! bt at tn+1

  REAL(DFP) :: wt(MAX_ORDER_TIME + 1, MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: wmt(MAX_ORDER_TIME + 1, MAX_ORDER_TIME + 1) = math%zero
  !! transpose of wt*mt
  !! needed to make bt
  !! this matrix is made when we call GetWt

  REAL(DFP) :: at(MAX_ORDER_TIME + 1) = math%zero
  !! At matrix

  REAL(DFP) :: at_left = math%zero
  !! At at tn

  REAL(DFP) :: at_right = math%zero
  !! At at tn+1

  REAL(DFP) :: tat(MAX_ORDER_TIME + 1) = math%zero
  !! integral of shape function of time times at

  REAL(DFP) :: rhs_m_u1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_m_v1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_m_a1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_k_u1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_k_v1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_k_a1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_c_u1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_c_v1(MAX_ORDER_TIME + 1) = math%zero
  REAL(DFP) :: rhs_c_a1(MAX_ORDER_TIME + 1) = math%zero

  LOGICAL(LGT) :: rhs_m_u1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_m_v1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_m_a1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_k_u1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_k_v1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_k_a1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_c_u1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_c_v1_zero(MAX_ORDER_TIME + 1) = math%yes
  LOGICAL(LGT) :: rhs_c_a1_zero(MAX_ORDER_TIME + 1) = math%yes

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
END TYPE TDGAlgorithm2_

!----------------------------------------------------------------------------
!                                              IsInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Check if the object is initiated

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(TDGAlgorithm2_), INTENT(IN) :: obj
    LOGICAL(LGT) :: ans
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Set@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Initiate Newmark-Beta method

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, elemsd, facetElemsd, &
                                 fe, alpha)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, facetElemsd
    CLASS(AbstractOneDimFE_), INTENT(inout) :: fe
    ! This is required for vst scheme alpha \= 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                MakeZeros@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Reset the TDGAlgorithm2_ object to zero values

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    ! internal varibales
    REAL(DFP), PARAMETER :: myzero = 0.0_DFP
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                  Display@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Display the content

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: msg
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                               Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary:  Deallocate the object

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Import data from toml table

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    TYPE(toml_table), INTENT(INOUT) :: table
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate kernel from the toml file

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(TDGAlgorithm2_), INTENT(INOUT) :: obj
    CHARACTER(*), INTENT(IN) :: tomlName
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    ! internal variables
    CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
    TYPE(toml_table), ALLOCATABLE :: table
    TYPE(toml_table), POINTER :: node
    INTEGER(I4B) :: origin, STAT
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TDGAlgorithm2_Class
