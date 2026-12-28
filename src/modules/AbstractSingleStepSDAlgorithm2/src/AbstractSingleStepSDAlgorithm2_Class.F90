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

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Base type of the single step semi discrete algorithms for
!   second order systems
!
! This module defines [[AbstractSingleStepSDAlgorithm2_]]. Its children
! hold the methods. A kernel uses the coefficients to assemble and solve
! the substeps of one time step of `M A + C V + K U = F`.

MODULE AbstractSingleStepSDAlgorithm2_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractSingleStepSDAlgorithm2_
PUBLIC :: AbstractSingleStepSDAlgorithm2ImportFromToml

!----------------------------------------------------------------------------
!                                             AbstractSingleStepSDAlgorithm2_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Base type of the single step semi discrete algorithms
!
! A single step method advances `M A + C V + K U = F` from `tn` to
! `t(n+1)`. It uses only the state at `tn`: `Un`, `Vn` and `An`. The
! step has `K` substeps, where `K = totalSubstep`. Each substep solves
! one linear system for its unknown `sol_k`. The unknown belongs to the
! time `tn + substepTime(k) dt`.
!
! The history of the step is the list
!
! `x = [Un, Vn, An, sol_1, ..., sol_K]`, with index `j = 1, ..., nhist+K`.
!
! Here `nhist = 3` is the number of entries of the state at `tn`.
! Substep `k` uses the entries with `j < nhist+k`. For substep `k`, the
! kernel assembles
!
! `T   = tanmat(1,k) M + tanmat(2,k) C + tanmat(3,k) K`
!
! `RHS = sum_j (rhs(1,j,k) M + rhs(2,j,k) C + rhs(3,j,k) K) x_j`
! `      + rhs_f1(k) F(tn) + rhs_f2(k) F2`
!
! After the last substep, the state at `t(n+1)` is
!
! `U = sum_j dis(j) x_j`, `V = sum_j vel(j) x_j`, `A = sum_j acc(j) x_j`
!
! The initial guess of `sol_k` is `sum_j initialGuess(j,k) x_j`.
! The Dirichlet values of substep `k` belong to the time
! `GetSubstepTime(tn, k)`.
!
! In the u-form (the default, `form = "U"`), `sol_k` is the displacement
! of substep `k`. In the a-form (`form = "A"`), it is the acceleration.
! The coefficient of the force is 1 in both forms. Hence `RHS` has the
! units of a force.
!
! Substep `k` writes the balance at the force time
! `tn + forceTime(k) dt`.
!
! - With `forceEvaluation = "I"` (interpolate, the default),
!   `F2 = F(t(n+1))`. The weights are `rhs_f1 = 1 - forceTime`
!   and `rhs_f2 = forceTime`.
! - With `forceEvaluation = "E"` (evaluate), `F2` is the force at
!   `GetForceTime(tn, k)`. Then `rhs_f1 = 0` and `rhs_f2 = 1`.
!
! A kernel with a nonlinear material needs the state of each substep and
! the weights of the balance:
!
! - `stateDis(:,k)`, `stateVel(:,k)` and `stateAcc(:,k)` give the
!   displacement, velocity and acceleration of substep `k` as
!   `sum_j stateDis(j,k) x_j`, and so on.
! - The balance of substep `k` is
!   `sum_m massWeight(m,k) M A_m + dampWeight(m,k) C V_m`
!   `  + fintWeight(m,k) Fint(U_m) = F` with `m = 0, ..., k`.
!   The state `m = 0` is the state at `tn`, the state `m > 0` is the
!   state of substep `m`.
!
! For a linear material, `Fint(U) = K U` gives the coefficients above.
! In the a-form, a Dirichlet value `UD` of substep `k` gives the
! acceleration `(UD - sum_j stateDis(j,k) x_j) / stateDis(nhist+k,k)`,
! where the sum skips `j = nhist+k`.
!
! A child defines its methods. A method routine of the child or
! `ImportFromToml` sets the parameters, nothing else.
! `Initiate(dt)` then computes the coefficients. They contain `dt`,
! so call `Initiate` again whenever `dt` changes.
!
! A child writes each method once, in the a-form, in `SetDefinition`.
! `Initiate` derives the coefficients of the kernel from it, and
! changes the unknowns to displacements for the u-form. The u-form
! needs a displacement that depends on the unknown of its substep.
! A Newmark method with `beta = 0` or an explicit substep works only in
! the a-form.
!
! @note
! Each real coefficient array has a logical array with the suffix
! `_zero`. It flags the entries that are zero. Call
! [[AbstractSingleStepSDAlgorithm2_:MakeZeros]] to update the flags.
! @endnote
!
! @note
! The type is a concrete parent, as `AbstractStfemAlgorithm2_` is. A new
! object of this type has no method, so `Initiate` gives no
! coefficients. A child overrides `SetDefinition`, `ImportFromToml1`,
! `Display` and `Deallocate`. It calls the routine of the parent through
! the parent component, for example
! `obj%AbstractSingleStepSDAlgorithm2_%Display(...)`. The exception is
! the toml import, see [[AbstractSingleStepSDAlgorithm2ImportFromToml]].
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractSingleStepSDAlgorithm2/examples/Initiate_test_2.F90)
!   states and weights of the balance
! - [test 3](|classes|AbstractSingleStepSDAlgorithm2/examples/SetDefinition_test_1.F90)
!   an object of the parent type
!
! See also: [[AbstractSingleStepSDAlgorithm2_:Initiate]],
! [[AbstractSingleStepSDAlgorithm2_:SetDefinition]]

TYPE :: AbstractSingleStepSDAlgorithm2_
  CHARACTER(16) :: name = ""
  !! name of the method, set by a method routine of the child
  CHARACTER(1) :: FORM = "U"
  !! "U": the unknowns are displacements, "A": accelerations
  CHARACTER(1) :: forceEvaluation = "I"
  !! "I": interpolate the force, "E": evaluate it at the force time
  LOGICAL(LGT) :: isInit = math%no
  !! true after `Initiate`
  INTEGER(I4B) :: nhist = 3
  !! number of entries of the state at `tn`: `Un`, `Vn` and `An`
  INTEGER(I4B) :: totalSubstep = math%zero_i
  !! number of substeps, that is linear solves, in one time step
  INTEGER(I4B) :: currentSubstep = math%one_i
  !! substep that the kernel solves next
  REAL(DFP) :: dt = math%zero
  !! time step size of the last `Initiate`
  REAL(DFP), ALLOCATABLE :: tanmat(:, :)
  !! coefficients of M, C and K in the tangent matrix, `(3, K)`
  LOGICAL(LGT), ALLOCATABLE :: tanmat_zero(:, :)
  !! zero flags of `tanmat`
  REAL(DFP), ALLOCATABLE :: rhs(:, :, :)
  !! coefficients of M, C and K times the history, `(3, nhist+K, K)`
  LOGICAL(LGT), ALLOCATABLE :: rhs_zero(:, :, :)
  !! zero flags of `rhs`
  REAL(DFP), ALLOCATABLE :: rhs_f1(:)
  !! coefficient of the force at `tn`, `(K)`
  LOGICAL(LGT), ALLOCATABLE :: rhs_f1_zero(:)
  !! zero flags of `rhs_f1`
  REAL(DFP), ALLOCATABLE :: rhs_f2(:)
  !! coefficient of the second force, `(K)`
  LOGICAL(LGT), ALLOCATABLE :: rhs_f2_zero(:)
  !! zero flags of `rhs_f2`
  REAL(DFP), ALLOCATABLE :: forceTime(:)
  !! force time of each substep divided by `dt`, from `tn`, `(K)`
  REAL(DFP), ALLOCATABLE :: substepTime(:)
  !! time of the unknown of each substep divided by `dt`, from `tn`
  REAL(DFP), ALLOCATABLE :: dis(:)
  !! displacement at `t(n+1)` times the history, `(nhist+K)`
  LOGICAL(LGT), ALLOCATABLE :: dis_zero(:)
  !! zero flags of `dis`
  REAL(DFP), ALLOCATABLE :: vel(:)
  !! velocity at `t(n+1)` times the history, `(nhist+K)`
  LOGICAL(LGT), ALLOCATABLE :: vel_zero(:)
  !! zero flags of `vel`
  REAL(DFP), ALLOCATABLE :: acc(:)
  !! acceleration at `t(n+1)` times the history, `(nhist+K)`
  LOGICAL(LGT), ALLOCATABLE :: acc_zero(:)
  !! zero flags of `acc`
  REAL(DFP), ALLOCATABLE :: initialGuess(:, :)
  !! initial guess of each unknown times the history, `(nhist+K, K)`
  LOGICAL(LGT), ALLOCATABLE :: initialGuess_zero(:, :)
  !! zero flags of `initialGuess`
  REAL(DFP), ALLOCATABLE :: initialGuessU(:, :)
  !! guess of the displacement of each substep, `(nhist+K, K)`, in the
  !! a-form history. The child sets it. In the u-form, `Initiate` turns
  !! it into `initialGuess`.
  REAL(DFP), ALLOCATABLE :: stateDis(:, :)
  !! displacement of each substep times the history, `(nhist+K, K)`
  LOGICAL(LGT), ALLOCATABLE :: stateDis_zero(:, :)
  !! zero flags of `stateDis`
  REAL(DFP), ALLOCATABLE :: stateVel(:, :)
  !! velocity of each substep times the history, `(nhist+K, K)`
  LOGICAL(LGT), ALLOCATABLE :: stateVel_zero(:, :)
  !! zero flags of `stateVel`
  REAL(DFP), ALLOCATABLE :: stateAcc(:, :)
  !! acceleration of each substep times the history, `(nhist+K, K)`
  LOGICAL(LGT), ALLOCATABLE :: stateAcc_zero(:, :)
  !! zero flags of `stateAcc`
  REAL(DFP), ALLOCATABLE :: massWeight(:, :)
  !! weight of `M A_m` in the balance of substep `k`, `(0:K, K)`
  LOGICAL(LGT), ALLOCATABLE :: massWeight_zero(:, :)
  !! zero flags of `massWeight`
  REAL(DFP), ALLOCATABLE :: dampWeight(:, :)
  !! weight of `C V_m` in the balance of substep `k`, `(0:K, K)`
  LOGICAL(LGT), ALLOCATABLE :: dampWeight_zero(:, :)
  !! zero flags of `dampWeight`
  REAL(DFP), ALLOCATABLE :: fintWeight(:, :)
  !! weight of `Fint(U_m)` in the balance of substep `k`, `(0:K, K)`
  LOGICAL(LGT), ALLOCATABLE :: fintWeight_zero(:, :)
  !! zero flags of `fintWeight`

CONTAINS

  PROCEDURE, PUBLIC, PASS(obj) :: SetDefinition => obj_SetDefinition
  !! Fills the a-form definition of the method; a child overrides it
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Computes the coefficients for a time step size
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    AllocateCoefficients => obj_AllocateCoefficients
  !! Allocates the coefficients for a number of substeps
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true if the coefficients are computed
  PROCEDURE, PUBLIC, PASS(obj) :: SetForm => obj_SetForm
  !! Sets the form, "U" or "A"
  PROCEDURE, PUBLIC, PASS(obj) :: GetForm => obj_GetForm
  !! Returns the form
  PROCEDURE, PUBLIC, PASS(obj) :: SetForceEvaluation => &
    obj_SetForceEvaluation
  !! Sets the force evaluation, "interpolate" or "evaluate"
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceEvaluation => &
    obj_GetForceEvaluation
  !! Returns the force evaluation, "I" or "E"
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceTime => obj_GetForceTime
  !! Returns the force time of a substep
  PROCEDURE, PUBLIC, PASS(obj) :: GetSubstepTime => obj_GetSubstepTime
  !! Returns the time of the unknown of a substep
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalSubstep => obj_GetTotalSubstep
  !! Returns the number of substeps
  PROCEDURE, PUBLIC, PASS(obj) :: GetCurrentSubstep => &
    obj_GetCurrentSubstep
  !! Returns the substep that the kernel solves next
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateCurrentSubstep => &
    obj_UpdateCurrentSubstep
  !! Moves to the next substep, after the last one back to the first
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  !! Sets the zero flags of the coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Resets the object to the state of a new object
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports the settings from a toml table; a child overrides it
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    ImportFromToml2 => obj_ImportFromToml2
  !! Imports the method and the settings from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Imports the method and the settings from toml data
END TYPE AbstractSingleStepSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                             SetDefinition
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Fill the a-form definition of the method
!
! Each child implements this routine for its methods. `Initiate` calls
! it, then derives the coefficients of the kernel.
!
! The routine first calls `obj%AllocateCoefficients(K)` with the number
! of substeps `K` of the method. Then it fills these components in the
! a-form history `x = [Un, Vn, An, A_1, ..., A_K]`, where `A_k` is the
! acceleration of substep `k`:
!
! - `substepTime(k)` and `forceTime(k)`
! - `stateDis(:,k)` and `stateVel(:,k)`. They may use the entries
!   `j <= nhist+k` only.
! - `massWeight`, `dampWeight` and `fintWeight`
! - `dis`, `vel` and `acc`, the state at `t(n+1)`
! - `initialGuess(:,k)`: the guess of `A_k`
! - `initialGuessU(:,k)`: the guess of the displacement of substep `k`
!
! The guesses may use the entries `j < nhist+k` only. The weights are
! scaled so that the coefficient of the force is 1. The routine does not
! fill `stateAcc`, because `Initiate` sets it to `A_k`.
!
! The routine must not use `form` or `forceEvaluation`.
!
! The routine of the parent type changes nothing, because the parent
! has no method. For a new object, `Initiate` then raises an error in a
! debug build, as for a child with no method chosen.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/SetDefinition_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetDefinition(obj, dt)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object, with its method chosen
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, `dt > 0`
  END SUBROUTINE obj_SetDefinition
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Compute the coefficients for a time step size
!
! The routine calls `SetDefinition` of the child, which fills the
! a-form definition of the method. Then it
!
! - sets `stateAcc(:,k)` to the unknown `A_k` of substep `k`,
! - changes the history to `[Un, Vn, An, U_1, ..., U_K]` in the u-form,
!   where `U_k` is the displacement of substep `k`. This changes the
!   states, the state at `t(n+1)` and the guesses. In the u-form,
!   `initialGuess` comes from `initialGuessU`.
! - computes `tanmat` and `rhs` from the weights and the states of the
!   balance. The coefficient of `x_j` in the balance goes to `rhs` with
!   the opposite sign.
! - computes `rhs_f1` and `rhs_f2` from `forceTime` and
!   `forceEvaluation`,
! - sets the zero flags with `MakeZeros`.
!
! A coefficient that is a sum of terms is set to zero when the terms
! cancel to round-off. So a coefficient that is zero in exact
! arithmetic gets its zero flag.
!
! It stores `dt`, sets `currentSubstep` to 1 and marks the object as
! initiated.
!
! @note
! Choose the method first, with a method routine of the child or with
! `ImportFromToml`. In debug builds, the routine raises an error in
! three cases. The object is then not initiated.
!
! - `dt` is not positive.
! - The definition uses an entry of a later substep.
! - The form is "U", and the displacement of a substep does not depend
!   on its unknown.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractSingleStepSDAlgorithm2/examples/Initiate_test_2.F90)
!   states and weights of the balance
!
! See also: [[AbstractSingleStepSDAlgorithm2_:SetDefinition]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, dt)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object, with its method chosen
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, `dt > 0`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                               AllocateCoefficients@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Allocate the coefficients for a number of substeps
!
! Sets `totalSubstep` and allocates every coefficient array and its zero
! flags for it. The history has `nhist + totalSubstep` entries. The
! routine sets the coefficients to zero and the flags to true.
! `SetDefinition` of a child calls it first.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_AllocateCoefficients(obj, totalSubstep)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    INTEGER(I4B), INTENT(IN) :: totalSubstep
    !! number of substeps, `totalSubstep >= 1`
  END SUBROUTINE obj_AllocateCoefficients
END INTERFACE

!----------------------------------------------------------------------------
!                                                        IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns true if the coefficients are computed
!
! `Initiate` sets the flag. `SetForm`, `SetForceEvaluation`, a method
! routine and `DEALLOCATE` clear it.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/SetForm_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    LOGICAL(LGT) :: ans
    !! true if initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Set the form, "U" or "A"
!
! Only the first letter counts, and case does not matter. The routine
! marks the object as not initiated, so call `Initiate` again.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/SetForm_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetForm(obj, FORM)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: FORM
    !! `"U"` or `"A"`. In debug builds, any other letter and an empty
    !! string raise an error.
  END SUBROUTINE obj_SetForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns the form, "U" or "A"
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/SetForm_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetForm(obj) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "U" or "A"
  END FUNCTION obj_GetForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Set the force evaluation, "interpolate" or "evaluate"
!
! Only the first letter counts, and case does not matter. The routine
! marks the object as not initiated, so call `Initiate` again.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetForceEvaluation(obj, option)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: option
    !! `"interpolate"` or `"evaluate"`. In debug builds, any other
    !! first letter and an empty string raise an error.
  END SUBROUTINE obj_SetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns the force evaluation, "I" or "E"
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetForceEvaluation(obj) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "I" or "E"
  END FUNCTION obj_GetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetForceTime@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns the force time of a substep
!
! The result is `t + forceTime(substep) dt`. A kernel with
! `forceEvaluation = "E"` evaluates the force at this time.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetForceTime(obj, t, substep) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object, initiated
    REAL(DFP), INTENT(IN) :: t
    !! time tn at the start of the step
    INTEGER(I4B), INTENT(IN) :: substep
    !! substep number, `1 <= substep <= totalSubstep`
    REAL(DFP) :: ans
    !! force time of the substep
  END FUNCTION obj_GetForceTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetSubstepTime@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns the time of the unknown of a substep
!
! The result is `t + substepTime(substep) dt`. The Dirichlet values of
! the substep belong to this time.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetSubstepTime(obj, t, substep) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object, initiated
    REAL(DFP), INTENT(IN) :: t
    !! time tn at the start of the step
    INTEGER(I4B), INTENT(IN) :: substep
    !! substep number, `1 <= substep <= totalSubstep`
    REAL(DFP) :: ans
    !! time of the unknown of the substep
  END FUNCTION obj_GetSubstepTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTotalSubstep@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns the number of substeps
!
! The number is known after `Initiate`. Before, it is zero.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTotalSubstep(obj) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    INTEGER(I4B) :: ans
    !! number of substeps
  END FUNCTION obj_GetTotalSubstep
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetCurrentSubstep@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Returns the substep that the kernel solves next
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCurrentSubstep(obj) RESULT(ans)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    INTEGER(I4B) :: ans
    !! current substep
  END FUNCTION obj_GetCurrentSubstep
END INTERFACE

!----------------------------------------------------------------------------
!                                               UpdateCurrentSubstep@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Move to the next substep
!
! After the last substep, the current substep is 1 again.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/GetSubstepTime_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_UpdateCurrentSubstep(obj)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_UpdateCurrentSubstep
END INTERFACE

!----------------------------------------------------------------------------
!                                                          MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Set the zero flags of the coefficients
!
! A flag is true when its coefficient is zero. Only zero and subnormal
! values count. A coefficient that is small because it contains a power
! of `dt` is not flagged. `Initiate` calls this routine.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/MakeZeros_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Display the content
!
! Displays `msg`, the settings and, after `Initiate`, the coefficients
! of every substep and of the state at `t(n+1)`. A child calls it with
! `obj%AbstractSingleStepSDAlgorithm2_%Display(...)` and then displays
! its parameters.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/Initiate_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Reset the object to the state of a new object
!
! Deallocates the coefficients and resets the settings: no method,
! form "U" and force evaluation "I". A child calls it with
! `obj%AbstractSingleStepSDAlgorithm2_%DEALLOCATE()` and also resets
! its parameters.
!
! Examples
!
! - [test 1](|classes|AbstractSingleStepSDAlgorithm2/examples/SetForm_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Import the keys that every method has
!
! Reads these keys from the table:
!
! - `form`: "U" (default) or "A".
! - `forceEvaluation`: "interpolate" (default) or "evaluate".
! - `dt`: optional time step size. If the table has it, the routine
!   calls `Initiate(dt)`. Otherwise the kernel must call `Initiate`
!   before it uses the coefficients.
!
! This is `ImportFromToml1` of the parent type. The parent has no
! method, so the routine reads no `methodName`. A child overrides
! `ImportFromToml1`: it resets the object, reads `methodName` and the
! parameters of the method, and calls its method routine. At the end it
! calls this routine with the whole object:
!
! `CALL AbstractSingleStepSDAlgorithm2ImportFromToml(obj=obj, table=table)`
!
! @note
! A child does not call
! `obj%AbstractSingleStepSDAlgorithm2_%ImportFromToml1(table)`. In
! that call, `obj` has the type of the parent. Then `Initiate(dt)` uses
! the `SetDefinition` of the parent and gives no coefficients.
! @endnote
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|AbstractSingleStepSDAlgorithm2/examples/SetDefinition_test_1.F90)
!   an object of the parent type

INTERFACE AbstractSingleStepSDAlgorithm2ImportFromToml
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object; a child has its method chosen
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE AbstractSingleStepSDAlgorithm2ImportFromToml

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Import the method and the settings from a toml file
!
! Reads the table `tomlName` from `afile` or `filename` and calls
! `ImportFromToml1` of the child with it.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(AbstractSingleStepSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table of the algorithm
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when afile is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table in debug mode; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

END MODULE AbstractSingleStepSDAlgorithm2_Class
