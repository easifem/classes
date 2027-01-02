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

MODULE SDAlgorithm2_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: SDAlgorithm2_
PUBLIC :: SDAlgorithm2Pointer_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-24
! summary:  Single step semi discrete algorithm for second order systems
!
! The object holds the parameters of a single step method and the
! coefficients of one time step. The methods are Newmark-beta,
! HHT-alpha, generalized-alpha, collocation and Houbolt. A kernel uses
! the coefficients to assemble and solve one step of
! $M \ddot{u} + C \dot{u} + K u = F$.
!
! A method routine sets only the parameters. The routines are
! `NewmarkBetaMethod`, `HHTAlphaMethod`, `GeneralizedAlphaMethod`,
! `CollocationMethod` and `HouboltMethod`. `ImportFromToml` does the same.
! `Initiate(dt)` then computes the coefficients.
! They already contain the time step size `dt`.
! Call `Initiate` again whenever `dt` changes.
!
! The kernel uses the coefficients as they are.
! It builds the tangent matrix `T` and the right hand side `RHS`:
!
! T = tanmat(1) M + tanmat(2) C + tanmat(3) K
!
! RHS = M (rhs_u1(1) Un + rhs_v1(1) Vn + rhs_a1(1) An)
!     + C (rhs_u1(2) Un + rhs_v1(2) Vn + rhs_a1(2) An)
!     + K (rhs_u1(3) Un + rhs_v1(3) Vn + rhs_a1(3) An)
!     + rhs_f2 F(n+1) + rhs_f1 F(n)
!
! Here `Un`, `Vn` and `An` are the displacement, velocity and acceleration
! at time tn. The kernel solves `T sol = RHS`.
! The state at time t(n+1) is then:
!
! U = dis(1) Un + dis(2) Vn + dis(3) An + dis(4) sol
!
! V = vel(1) Un + vel(2) Vn + vel(3) An + vel(4) sol
!
! A = acc(1) Un + acc(2) Vn + acc(3) An + acc(4) sol
!
! Newmark-beta and HHT-alpha are special cases of the generalized-alpha
! method of Chung and Hulbert (1993). That method writes the balance as
!
! M A(n+1-alphaM) + C V(n+1-alphaF) + K U(n+1-alphaF) = F(n+1-alphaF)
!
! Here X(n+1-a) = (1-a) X(n+1) + a X(n). Newmark has `alphaM` = `alphaF` = 0.
! HHT has `alphaM` = 0 and `alphaF` = -alpha.
! The coefficient of the force is 1 in both forms below.
! So `RHS` has the units of force.
!
! Two forms are available.
!
! - In the u-form (default, `form` = "U"), `sol` is the displacement at
!   t(n+1). The coefficient of K in `T` is 1-alphaF. This is the effective
!   stiffness form of the textbooks. Newmark gives
!   T = M/(beta dt^2) + gamma C/(beta dt) + K.
! - In the a-form (`form` = "A"), `sol` is the acceleration at t(n+1).
!   The coefficient of M in `T` is 1-alphaM. Newmark gives
!   T = M + gamma dt C + beta dt^2 K.
!
! Each method writes the balance at the force time
! `t_f` = tn + `forceTime` `dt`. The value of `forceTime` is 1 for Newmark
! and Houbolt, and 1-alphaF for HHT and generalized-alpha. It is `theta`
! for collocation.
! The kernel gets the force of that balance in one of two ways.
! The choice is `forceEvaluation`:
!
! - "I" interpolates the force (default).
!   It gives F(t_f) = (1-forceTime) F(n) + forceTime F(n+1).
!   So `rhs_f1` = 1-forceTime and `rhs_f2` = forceTime.
!   The kernel needs only the forces at tn and t(n+1).
! - "E" evaluates the force. The kernel evaluates it at `t_f`, using
!   `GetForceTime`, and passes it as F(n+1). Then `rhs_f1` = 0 and
!   `rhs_f2` = 1.
!
! Both ways agree when the force is linear in time inside the step.
! Dirichlet values are always given at t(n+1).

TYPE :: SDAlgorithm2_
  CHARACTER(4) :: name = "NEWM"
  !! name of the method: NEWM, HHTA, GENA, COLL, HOUB
  CHARACTER(1) :: FORM = "U"
  !! U: displacement is the unknown, A: acceleration is the unknown
  LOGICAL(LGT) :: isInit = math%no
  !! true after Initiate, false after a parameter changes

  REAL(DFP) :: alphaM = math%zero
  !! generalized-alpha parameter of the inertia term, zero for Newmark,
  !! HHT and collocation
  REAL(DFP) :: alphaF = math%zero
  !! generalized-alpha parameter of the other terms, zero for Newmark and
  !! collocation, -alpha for HHT
  REAL(DFP) :: beta = 0.25_DFP
  !! Newmark beta parameter
  REAL(DFP) :: gamma = math%half
  !! Newmark gamma parameter
  REAL(DFP) :: theta = math%one
  !! Collocation (Wilson) theta parameter, 1 for other methods
  REAL(DFP) :: dt = math%zero
  !! time step size used in the last Initiate
  CHARACTER(1) :: forceEvaluation = "I"
  !! I: interpolate the force, E: evaluate the force at the force time
  REAL(DFP) :: forceTime = math%one
  !! force time ratio, t_f = tn + forceTime dt, set by Initiate

  REAL(DFP) :: tanmat(3) = math%zero
  !! coefficients of M, C, K in the tangent matrix
  LOGICAL(LGT) :: tanmat_zero(3) = math%yes
  !! true where tanmat is zero

  REAL(DFP) :: rhs_u1(3) = math%zero
  !! coefficients of M Un, C Un, K Un in the right hand side
  LOGICAL(LGT) :: rhs_u1_zero(3) = math%yes
  !! true where rhs_u1 is zero

  REAL(DFP) :: rhs_v1(3) = math%zero
  !! coefficients of M Vn, C Vn, K Vn in the right hand side
  LOGICAL(LGT) :: rhs_v1_zero(3) = math%yes
  !! true where rhs_v1 is zero

  REAL(DFP) :: rhs_a1(3) = math%zero
  !! coefficients of M An, C An, K An in the right hand side
  LOGICAL(LGT) :: rhs_a1_zero(3) = math%yes
  !! true where rhs_a1 is zero

  REAL(DFP) :: rhs_f1 = math%zero
  !! coefficient of the force at tn in the right hand side
  LOGICAL(LGT) :: rhs_f1_zero = math%yes
  !! true if rhs_f1 is zero

  REAL(DFP) :: rhs_f2 = math%zero
  !! coefficient of the force at t(n+1) in the right hand side
  LOGICAL(LGT) :: rhs_f2_zero = math%yes
  !! true if rhs_f2 is zero

  REAL(DFP) :: dis(4) = math%zero
  !! coefficients of Un, Vn, An, sol in the displacement at t(n+1)
  LOGICAL(LGT) :: dis_zero(4) = math%yes
  !! true where dis is zero

  REAL(DFP) :: vel(4) = math%zero
  !! coefficients of Un, Vn, An, sol in the velocity at t(n+1)
  LOGICAL(LGT) :: vel_zero(4) = math%yes
  !! true where vel is zero

  REAL(DFP) :: acc(4) = math%zero
  !! coefficients of Un, Vn, An, sol in the acceleration at t(n+1)
  LOGICAL(LGT) :: acc_zero(4) = math%yes
  !! true where acc is zero

  REAL(DFP) :: initialGuess(3) = math%zero
  !! coefficients of Un, Vn, An in the initial guess of sol
  LOGICAL(LGT) :: initialGuess_zero(3) = math%yes
  !! true where initialGuess is zero

CONTAINS

  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Reset parameters and coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content
  PROCEDURE, PUBLIC, PASS(obj) :: MakeZeros => obj_MakeZeros
  !! Set the zero flags from the coefficients
  PROCEDURE, PUBLIC, PASS(obj) :: NewmarkBetaMethod => obj_NewmarkBetaMethod
  !! Set the parameters of Newmark-beta method
  PROCEDURE, PUBLIC, PASS(obj) :: HHTAlphaMethod => obj_HHTAlphaMethod
  !! Set the parameters of HHT-alpha method
  PROCEDURE, PUBLIC, PASS(obj) :: GeneralizedAlphaMethod => &
    obj_GeneralizedAlphaMethod
  !! Set the parameters of generalized-alpha method
  PROCEDURE, PUBLIC, PASS(obj) :: CollocationMethod => obj_CollocationMethod
  !! Set the parameters of collocation method
  PROCEDURE, PUBLIC, PASS(obj) :: HouboltMethod => obj_HouboltMethod
  !! Set the parameters of single-step Houbolt method
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Compute the coefficients for a time step size
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! True if the coefficients are computed
  PROCEDURE, PUBLIC, PASS(obj) :: SetForm => obj_SetForm
  !! Select the u-form or the a-form
  PROCEDURE, PUBLIC, PASS(obj) :: GetForm => obj_GetForm
  !! Get the form, U or A
  PROCEDURE, PUBLIC, PASS(obj) :: SetForceEvaluation => &
    obj_SetForceEvaluation
  !! Select how the force is obtained, interpolate or evaluate
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceEvaluation => &
    obj_GetForceEvaluation
  !! Get how the force is obtained, I or E
  PROCEDURE, PUBLIC, PASS(obj) :: GetForceTime => obj_GetForceTime
  !! Get the time at which the force is evaluated
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import parameters from a toml table
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import parameters from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import parameters from toml
END TYPE SDAlgorithm2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Pointer to an SDAlgorithm2_ object
!
! The type wraps a pointer to [[SDAlgorithm2_]]. Use it to build arrays
! of pointers to algorithm objects.

TYPE SDAlgorithm2Pointer_
  TYPE(SDAlgorithm2_), POINTER :: ptr => NULL()
  !! pointer to the algorithm object, null by default
END TYPE SDAlgorithm2Pointer_

!----------------------------------------------------------------------------
!                                                         NewmarkBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the parameters of Newmark-beta method
!
! Selects the Newmark-beta method and stores its parameters `beta` and
! `gamma`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. Then it stores the method
! parameters. The coefficients are not computed here.
!
! @note
! Call `Initiate(dt)` afterwards. Until then, `IsInitiated` returns
! `.FALSE.`.
! @endnote
!
! With `h = dt`, `Initiate(dt)` gives these tangent coefficients.
! In the u-form, `tanmat = (1/(beta h^2), gamma/(beta h), 1)`.
! In the a-form, `tanmat = (1, gamma h, beta h^2)`.
!
! Changes:
!   - 2026-11-12: Only sets parameters; added form. Coefficients are
!     computed by Initiate and are K-normalized in the u-form.
!   - 2026-12-17: Keeps the form and the force evaluation option.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_2.F90)
!   the form and the force evaluation option are kept
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_NewmarkBetaMethod(obj, beta, gamma, FORM)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Newmark `beta`, default is 0.25
    REAL(DFP), OPTIONAL, INTENT(IN) :: gamma
    !! Newmark `gamma`, default is 0.5
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_NewmarkBetaMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                      HHTAlphaMethod@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary:  Set the parameters of Hilber-Hughes-Taylor alpha method
!
! Selects the Hilber-Hughes-Taylor (HHT) alpha method and stores its
! parameters.
!
! The method solves this balance at each step.
!
! `M A(n+1) + (1+alpha) (C V(n+1) + K U(n+1))`
! `- alpha (C Vn + K Un) = F`
!
! The usual range is `-1/3 <= alpha <= 0`. The routine does not check it.
! The method is the generalized-alpha method with `alphaM = 0` and
! `alphaF = -alpha`. These two values are the ones stored in `obj`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. The coefficients are not computed
! here.
!
! @note
! Call `Initiate(dt)` afterwards. Until then, `IsInitiated` returns
! `.FALSE.`.
! @endnote
!
! Changes:
!   - 2026-11-12: Only sets parameters; added form. Coefficients are
!     computed by Initiate.
!   - 2026-11-12: alpha is stored as alphaF = -alpha, alphaM = 0.
!   - 2026-12-17: Keeps the form and the force evaluation option.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/HHTAlphaMethod_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_2.F90)
!   the form and the force evaluation option are kept
!
! See also: [[obj_Initiate]], [[obj_GeneralizedAlphaMethod]]

INTERFACE
  MODULE SUBROUTINE obj_HHTAlphaMethod(obj, alpha, beta, gamma, FORM)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! HHT `alpha`, default is -0.3
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Newmark `beta`, default is `(1-alpha)**2/4`
    REAL(DFP), OPTIONAL, INTENT(IN) :: gamma
    !! Newmark `gamma`, default is `(1-2*alpha)/2`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_HHTAlphaMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                              GeneralizedAlphaMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary:  Set the parameters of generalized-alpha method
!
! Selects the generalized-alpha method (Chung and Hulbert, 1993) and
! stores its parameters.
!
! The method solves this balance at each step.
!
! `M A(n+1-alphaM) + C V(n+1-alphaF) + K U(n+1-alphaF)`
! `= F(n+1-alphaF)`
!
! Here `X(n+1-a) = (1-a) X(n+1) + a X(n)`.
!
! By default the routine uses the optimal parameters for the spectral
! radius `rhoInf` at infinite frequency. With `rhoInf = 1` there is no
! dissipation. With `rhoInf = 0` the dissipation is maximal.
!
! You can replace `alphaM` or `alphaF` with your own value. If you do
! not give `beta` and `gamma`, the routine computes them from the final
! `alphaM` and `alphaF`. This keeps the method second order accurate.
! With these `beta` and `gamma`, the method is unconditionally stable for
! `alphaM <= alphaF <= 1/2`.
!
! Special cases are Newmark (`alphaM = alphaF = 0`), HHT-alpha
! (`alphaM = 0`, `alphaF = -alpha`) and WBZ-alpha (`alphaF = 0`).
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. The coefficients are not computed
! here.
!
! @note
! Call `Initiate(dt)` afterwards. Until then, `IsInitiated` returns
! `.FALSE.`.
! @endnote
!
! @note
! In debug builds the routine checks the parameters.
!
! - `rhoInf = -1` (division by zero) and `alphaF >= 1` (the stiffness
!   leaves the tangent or changes its sign) raise an error.
! - `rhoInf` outside `[0, 1]`, or parameters that break the condition of
!   unconditional stability, `alphaM <= alphaF <= 1/2` and
!   `beta >= 1/4 + (alphaF - alphaM) / 2`, raise a warning. Such values
!   can be chosen on purpose, so the routine accepts them.
!
! A release build does not check them.
! @endnote
!
! Formula:
!   $$ \alpha_m = \frac{2\rho_\infty - 1}{\rho_\infty + 1}, \quad
!      \alpha_f = \frac{\rho_\infty}{\rho_\infty + 1} $$
!   $$ \gamma = \frac{1}{2} - \alpha_m + \alpha_f, \quad
!      \beta = \frac{1}{4} (1 - \alpha_m + \alpha_f)^2 $$
!
! Changes:
!   - 2026-12-17: Keeps the form and the force evaluation option.
!   - 2026-12-18: Unstable parameters raise a warning, not an error;
!     `rhoInf = -1` and `alphaF >= 1` raise one error (#1704).
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/GeneralizedAlphaMethod_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/GeneralizedAlphaMethod_test_2.F90)
!   errors and warnings for unstable or undefined parameters
! - [test 2](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_2.F90)
!   the form and the force evaluation option are kept
!
! See also: [[obj_HHTAlphaMethod]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_GeneralizedAlphaMethod(obj, rhoInf, alphaM, &
                                               alphaF, beta, gamma, FORM)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: rhoInf
    !! spectral radius at infinite frequency, `0 <= rhoInf <= 1`,
    !! default is 0.8
    REAL(DFP), OPTIONAL, INTENT(IN) :: alphaM
    !! default is `(2*rhoInf - 1)/(rhoInf + 1)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alphaF
    !! default is `rhoInf/(rhoInf + 1)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! default is `(1 - alphaM + alphaF)**2/4`
    REAL(DFP), OPTIONAL, INTENT(IN) :: gamma
    !! default is `1/2 - alphaM + alphaF`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_GeneralizedAlphaMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                   CollocationMethod@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary:  Set the parameters of collocation method
!
! Selects the collocation method and stores its parameters `beta`,
! `gamma` and `theta`. The defaults give the Wilson-theta method.
!
! The method writes the balance at `tn + theta dt`. It uses the Newmark
! relations over the step `theta dt`. Then it interpolates the
! acceleration linearly to `t(n+1)`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. The coefficients are not computed
! here.
!
! @note
! Call `Initiate(dt)` afterwards. Until then, `IsInitiated` returns
! `.FALSE.`.
! @endnote
!
! @note
! `theta` must not be zero. In debug builds, `Initiate` checks it.
! @endnote
!
! Changes:
!   - 2026-11-12: Only sets parameters; added form. Coefficients are
!     computed by Initiate.
!   - 2026-12-17: Keeps the form and the force evaluation option.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/CollocationMethod_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_2.F90)
!   the form and the force evaluation option are kept
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_CollocationMethod(obj, beta, gamma, theta, FORM)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Newmark `beta`, default is 1/6
    REAL(DFP), OPTIONAL, INTENT(IN) :: gamma
    !! Newmark `gamma`, default is 0.5
    REAL(DFP), OPTIONAL, INTENT(IN) :: theta
    !! collocation `theta`, default is 1.4 (Wilson theta)
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_CollocationMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Compute the coefficients for a time step size
!
! Computes the coefficients of the method for the time step size `dt`.
!
! The routine does these steps.
!
! 1. It computes `tanmat`, `rhs_u1`, `rhs_v1`, `rhs_a1`, `dis`, `vel`,
!    `acc` and `initialGuess`. It uses the stored parameters, the method
!    name and the form.
! 2. It sets `forceTime` to `theta * (1 - alphaF)`. This is 1 for
!    Newmark and Houbolt, `1-alphaF` for HHT and generalized-alpha, and
!    `theta` for collocation.
! 3. It sets the force weights `rhs_f1` and `rhs_f2`. With
!    interpolation, they are `1 - forceTime` and `forceTime`. With
!    evaluation, they are 0 and 1.
! 4. It stores `dt` and marks the object as initiated.
!
! The coefficients already contain `dt`. The kernel does not multiply
! them by `dt`.
!
! `initialGuess` gives a start value of `sol` for an iterative solver.
!
! - In the u-form it is the Newmark predictor of the displacement,
!   `Un + h Vn + h^2 (1/2 - beta) An`. Here `h` is `theta dt` for
!   collocation and `dt` for the other methods.
!   Houbolt uses `Un + h Vn + h^2 An / 2`, which is the displacement for
!   `A(n+1) = An`.
! - In the a-form it is the acceleration `An`.
!
! @note
! Call `Initiate` again whenever `dt`, a method parameter, the form or
! the force evaluation changes.
! @endnote
!
! @note
! In debug builds the routine checks that `dt > 0`, that `theta` is not
! zero, that `beta` is not zero in the u-form and that the method name is
! known. If a check fails, it raises an error, computes nothing and
! leaves the object not initiated. Release builds do not check the input.
! @endnote
!
! Changes:
!   - 2026-12-17: The initial guess of the u-form is the predictor of the
!     displacement. Before, it was zero.
!   - 2026-12-18: A failed check leaves the object not initiated. The
!     checks run in debug builds only, as the classes convention
!     requires (#1713).
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/HHTAlphaMethod_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/CollocationMethod_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/Initiate_test_2.F90)
!   initial guess
! - [test 3](|classes|SDAlgorithm2/examples/Initiate_test_3.F90)
!   wrong input
!
! See also: [[obj_IsInitiated]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj, dt)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, `dt > 0`
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         IsInitiated@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Returns true if the coefficients are computed
!
! Tells whether the coefficients are up to date.
!
! The answer is true after `Initiate`. It becomes false after a method
! routine, `SetForm`, `SetForceEvaluation` or `Deallocate`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the object is initiated
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(SDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    LOGICAL(LGT) :: ans
    !! true if initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Select the u-form or the a-form
!
! Selects the form of the algorithm.
!
! In the u-form, the unknown of the step is the displacement. In the
! a-form, the unknown is the acceleration.
!
! The routine uses only the first letter of `FORM`, in upper or lower
! case. It marks the object as not initiated.
!
! @note
! Call `Initiate(dt)` again after `SetForm`.
! @endnote
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/GetForceTime_test_1.F90)
!
! See also: [[obj_GetForm]]

INTERFACE
  MODULE SUBROUTINE obj_SetForm(obj, FORM)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used. In debug builds,
    !! any other letter and an empty string raise an error.
  END SUBROUTINE obj_SetForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetForm@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Get the form
!
! Returns the form of the algorithm.
!
! The default form is `"U"`.
!
! Returns:
!   ans : CHARACTER(1) - `"U"` if the displacement is the unknown,
!   `"A"` if the acceleration is the unknown
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
!
! See also: [[obj_SetForm]]

INTERFACE
  MODULE FUNCTION obj_GetForm(obj) RESULT(ans)
    CLASS(SDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "U" or "A"
  END FUNCTION obj_GetForm
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Select how the force of the balance is obtained
!
! Selects how the kernel gets the force of the balance.
!
! Each method writes the balance at the force time. The force at that
! time can be obtained in two ways.
!
! - Interpolate (default). The kernel passes the forces at `tn` and
!   `t(n+1)`. The weights are `rhs_f1 = 1 - forceTime` and
!   `rhs_f2 = forceTime`.
! - Evaluate. The kernel evaluates the force at the force time and
!   passes it as the force at `t(n+1)`. The weights are `rhs_f1 = 0` and
!   `rhs_f2 = 1`. Use `GetForceTime` to get the force time.
!
! The routine uses only the first letter of `option`, in upper or lower
! case. It marks the object as not initiated.
!
! @note
! Call `Initiate(dt)` again after `SetForceEvaluation`.
! @endnote
!
! @note
! The method routines (`NewmarkBetaMethod` and the others) keep the
! option. You can call `SetForceEvaluation` before or after them.
! @endnote
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/GetForceTime_test_1.F90)
!
! See also: [[obj_GetForceTime]], [[obj_GetForceEvaluation]]

INTERFACE
  MODULE SUBROUTINE obj_SetForceEvaluation(obj, option)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: option
    !! `"interpolate"` or `"evaluate"`, only the first letter is used.
    !! In debug builds, any other letter and an empty string raise an
    !! error.
  END SUBROUTINE obj_SetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetForceEvaluation@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Get how the force of the balance is obtained
!
! Returns how the kernel gets the force of the balance.
!
! The default is `"I"`.
!
! Returns:
!   ans : CHARACTER(1) - `"I"` for interpolate, `"E"` for evaluate
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Initiate_test_1.F90)
! - [test 1](|classes|SDAlgorithm2/examples/ImportFromToml_test_1.F90)
!
! See also: [[obj_SetForceEvaluation]]

INTERFACE
  MODULE FUNCTION obj_GetForceEvaluation(obj) RESULT(ans)
    CLASS(SDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(1) :: ans
    !! "I" or "E"
  END FUNCTION obj_GetForceEvaluation
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetForceTime@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-12
! summary: Get the time at which the force of the balance is evaluated
!
! The routine returns `t + forceTime * dt`. Here `t` is the time tn at the
! start of the step. The value `dt` is the time step size of the last
! `Initiate`.
!
! The value of `forceTime` is 1 for Newmark and 1-alphaF for HHT and
! generalized-alpha. It is `theta` for collocation.
!
! A kernel that uses `forceEvaluation = "E"` evaluates its loads at this
! time.
!
! @note
! The object must be initiated. In debug mode, the routine raises an
! error otherwise.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - force time `t + forceTime * dt`
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/GetForceTime_test_1.F90)
!
! See also: [[obj_SetForceEvaluation]]

INTERFACE
  MODULE FUNCTION obj_GetForceTime(obj, t) RESULT(ans)
    CLASS(SDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object, initiated
    REAL(DFP), INTENT(IN) :: t
    !! time tn at the start of the step
    REAL(DFP) :: ans
    !! force time tn + forceTime dt
  END FUNCTION obj_GetForceTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                       HouboltMethod@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the parameters of single-step Houbolt method
!
! Selects the single-step Houbolt method of Chung and Hulbert (1994) and
! stores its parameter `gamma1`.
!
! Without damping, the displacements satisfy the recurrence of the
! classical Houbolt method, which uses `U(n-1)` and `U(n-2)`. The
! single-step method uses only `Un`, `Vn` and `An`. So the kernel uses the
! coefficients as for the other methods, and the method starts from `U0`,
! `V0` and `A0`. `A0` must satisfy the balance at `t = 0`.
!
! With `h = dt` and `beta1 = (1/2 + gamma1)/2`, one step is:
!
! $$ M A_{n+1} - \frac{1}{2} M A_n
!    + \frac{1 + \beta_1}{(2 \beta_1)^2} C V_{n+1}
!    + \frac{\beta_1 - 1}{(2 \beta_1)^2} C V_n
!    + \frac{1}{2 \beta_1} K U_{n+1}
!    = \frac{1}{2 \beta_1} F_{n+1} $$
! $$ U_{n+1} = U_n + h V_n
!    + h^2 ((1/2 - \beta_1) A_n + \beta_1 A_{n+1}) $$
! $$ V_{n+1} = V_n
!    + h (\frac{1}{2} (1/2 - \gamma_1) A_n + \gamma_1 A_{n+1}) $$
!
! The method is second order accurate in the displacement and
! unconditionally stable. It removes the high frequencies in about one
! step.
!
! The parameter `gamma1` does not change the stability. It changes the
! velocity and the acceleration:
!
! - `gamma1 = 3/2` (default) gives the smallest error of the velocity,
!   which is second order accurate. The method is then the same as
!   `GeneralizedAlphaMethod` with `rhoInf = 0`. The velocity can overshoot
!   in the first steps if `dt` is large.
! - `gamma1 = 1/2` avoids the overshoot of the velocity. The velocity is
!   then only first order accurate.
!
! @note
! The stored `An` converges to the acceleration divided by `beta1`, with
! first order. So it is the acceleration only for `gamma1 = 3/2`. For
! `gamma1 = 1/2` it is two times the acceleration.
! @endnote
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It stores `gamma1` in `gamma` and
! `beta1` in `beta`. The coefficients are not computed here.
!
! @note
! Call `Initiate(dt)` afterwards. Until then, `IsInitiated` returns
! `.FALSE.`. In debug builds the routine checks `gamma1 > -1/2`.
! @endnote
!
! With the default `gamma1`, `Initiate(dt)` gives these tangent
! coefficients. In the u-form, `tanmat = (2/h^2, 3/(2 h), 1)`.
! In the a-form, `tanmat = (2, 3 h/2, h^2)`.
!
! Reference: J. Chung and G. M. Hulbert, A family of single-step Houbolt
! time integration algorithms for structural dynamics, Comput. Methods
! Appl. Mech. Engrg. 118 (1994) 1-11.
!
! Changes:
!   - 2026-12-17: Implemented and bound to the type; added gamma1 and
!     FORM.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/HouboltMethod_test_1.F90)
! - [test 3](|classes|SDAlgorithm2/examples/ImportFromToml_test_3.F90)
!   import from toml
!
! See also: [[obj_Initiate]], [[obj_GeneralizedAlphaMethod]]

INTERFACE
  MODULE SUBROUTINE obj_HouboltMethod(obj, gamma1, FORM)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    REAL(DFP), OPTIONAL, INTENT(IN) :: gamma1
    !! coefficient of `dt A(n+1)` in `V(n+1)`, `gamma1 > -1/2`,
    !! default is 3/2
    CHARACTER(*), OPTIONAL, INTENT(IN) :: FORM
    !! `"U"` or `"A"`, only the first letter is used; default is the
    !! current form of `obj`, which is `"U"` for a new object
  END SUBROUTINE obj_HouboltMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                           MakeZeros@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Set the zero flags from the coefficients
!
! The routine sets each `*_zero` flag to true where the matching
! coefficient is zero. A kernel can then skip the terms with a zero
! coefficient. `Initiate` calls this routine.
!
! Only zero and subnormal values are zero. The coefficients contain
! powers of `dt`, so a coefficient can be small but not zero, for
! example `dis(3) = dt^2 (1/2 - beta)` in the a-form. Such a
! coefficient keeps a false flag.
!
! Changes:
!
!   - 2027-01-02: Flags only zero and subnormal values. Before, it also
!     flagged every coefficient with `|c| <= 1e-10` (#1980).
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/MakeZeros_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/MakeZeros_test_2.F90)
!   small coefficients for a small dt
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_MakeZeros(obj)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_MakeZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Display the content
!
! The routine prints `msg`. Then it prints the parameters, the
! coefficients and their zero flags.
!
! Changes:
!
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(SDAlgorithm2_), INTENT(IN) :: obj
    !! algorithm object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number, default is stdout
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Reset parameters and coefficients
!
! The routine sets the parameters to the defaults of the Newmark-beta
! method. It sets the coefficients to zero and all zero flags to true.
! It also marks the object as not initiated.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-06
! summary: Import data from toml table
!
! The routine first resets the object. Then it reads these keys from the
! table:
!
! - `methodName`: the default is "NEWM". Only the first four letters
!   count, and case does not matter.
! - `form`: "U" (default) or "A".
! - `forceEvaluation`: "interpolate" (default) or "evaluate".
! - `dt`: optional time step size.
!
! The table also holds a sub table named after `methodName`. It gives the
! parameters of the method:
!
! - Newmark ("Newmark" or "Trapezoidal"): `beta`, `gamma`
! - HHT-alpha ("HHTAlpha"): `alpha`, `beta`, `gamma`
! - generalized-alpha ("GeneralizedAlpha"): `rhoInf`, `alphaM`, `alphaF`,
!   `beta`, `gamma`
! - collocation ("Collocation"): `beta`, `gamma`, `theta`
! - single-step Houbolt ("Houbolt"): `gamma1`
!
! A missing parameter takes the default of the method routine.
!
! If the table has `dt`, the routine calls `Initiate(dt)`. Otherwise the
! kernel must call `Initiate` before it uses the coefficients.
!
! ```toml
! [timeIntegration]
! methodName = "GeneralizedAlpha"
! form = "U"
! forceEvaluation = "interpolate"
! dt = 0.01
! [timeIntegration.GeneralizedAlpha]
! rhoInf = 0.8
! ```
!
! Changes:
!   - 2026-11-12: Added `form`, `forceEvaluation` and `dt` keys. Removed
!     user defined coefficient tables. An unknown `methodName` is an
!     error in debug mode.
!   - 2026-11-12: Added generalized-alpha method.
!   - 2026-12-17: Added single-step Houbolt method.
!   - 2026-12-17: A `methodName` with fewer than four letters is safe.
!   - 2026-12-18: In debug builds, the routine reads no other key after
!     an unknown `methodName`.
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|SDAlgorithm2/examples/ImportFromToml_test_3.F90)
!   Houbolt
! - [test 5](|classes|SDAlgorithm2/examples/ImportFromToml_test_5.F90)
!   short names
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Import parameters from a toml file
!
! The routine reads the toml file and finds the table `tomlName`.
! It then passes that table to [[obj_ImportFromToml1]].
!
! In a debug build, the routine also prints the table if `printToml` is
! true.
!
! Changes:
!
!   - 2026-12-17: `printToml = .FALSE.` prints nothing
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|SDAlgorithm2/examples/ImportFromToml_test_2.F90)
! - [test 4](|classes|SDAlgorithm2/examples/ImportFromToml_test_4.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(SDAlgorithm2_), INTENT(INOUT) :: obj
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

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SDAlgorithm2_Class
