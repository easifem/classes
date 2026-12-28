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
! summary: Single step algorithms with one linear solve per time step
!
! This module defines [[SingleSolveSDAlgorithm2_]]. It holds the
! Newmark-beta, HHT-alpha, generalized-alpha, collocation and single-step
! Houbolt methods for `M A + C V + K U = F`.

MODULE SingleSolveSDAlgorithm2_Class
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: SingleSolveSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                    SingleSolveSDAlgorithm2_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Single step algorithms with one linear solve per time step
!
! Each method of this type has one substep. The kernel solves one linear
! system per time step. The data of the step and its use by a kernel are
! those of [[AbstractSingleStepSDAlgorithm2_]], with `K = 1`.
!
! The methods are
!
! - Newmark-beta, name `NEWM`, see `NewmarkBetaMethod`,
! - HHT-alpha, name `HHTA`, see `HHTAlphaMethod`,
! - generalized-alpha, name `GENA`, see `GeneralizedAlphaMethod`,
! - collocation, name `COLL`, see `CollocationMethod`,
! - single-step Houbolt, name `HOUB`, see `HouboltMethod`.
!
! They use the Newmark relations
!
! `U(n+1) = Un + h Vn + h^2 ((1/2 - beta) An + beta A(n+1))`
! `V(n+1) = Vn + h ((1 - gamma) An + gamma A(n+1))`
!
! with `h = dt`, or `h = theta dt` for collocation. The coefficients are
! the same as those of `SDAlgorithm2_`. The one difference is the time
! of the unknown of collocation: `substepTime = theta`, because the
! unknown belongs to `tn + theta dt`.
!
! A method routine or `ImportFromToml` chooses the method. Then
! `Initiate(dt)` computes the coefficients.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
! - [test 2](|classes|SingleSolveSDAlgorithm2/examples/GeneralizedAlphaMethod_test_1.F90)
!
! See also: [[AbstractSingleStepSDAlgorithm2_]]

TYPE, EXTENDS(AbstractSingleStepSDAlgorithm2_) :: SingleSolveSDAlgorithm2_
  REAL(DFP) :: alphaM = math%zero
  !! weight of `An` in the inertia term of the balance
  REAL(DFP) :: alphaF = math%zero
  !! weight of `tn` in the other terms of the balance
  REAL(DFP) :: beta = 0.25_DFP
  !! Newmark `beta`; `beta1` of the single-step Houbolt method
  REAL(DFP) :: gamma = math%half
  !! Newmark `gamma`; `gamma1` of the single-step Houbolt method
  REAL(DFP) :: theta = math%one
  !! collocation `theta`
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: NewmarkBetaMethod => obj_NewmarkBetaMethod
  !! Chooses the Newmark-beta method
  PROCEDURE, PUBLIC, PASS(obj) :: HHTAlphaMethod => obj_HHTAlphaMethod
  !! Chooses the HHT-alpha method
  PROCEDURE, PUBLIC, PASS(obj) :: GeneralizedAlphaMethod => &
    obj_GeneralizedAlphaMethod
  !! Chooses the generalized-alpha method
  PROCEDURE, PUBLIC, PASS(obj) :: CollocationMethod => obj_CollocationMethod
  !! Chooses the collocation method
  PROCEDURE, PUBLIC, PASS(obj) :: HouboltMethod => obj_HouboltMethod
  !! Chooses the single-step Houbolt method
  PROCEDURE, PUBLIC, PASS(obj) :: SetDefinition => obj_SetDefinition
  !! Fills the a-form definition of the method
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Resets the object to the state of a new object
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Imports the method and the settings from a toml table
END TYPE SingleSolveSDAlgorithm2_

!----------------------------------------------------------------------------
!                                                  NewmarkBetaMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose the Newmark-beta method
!
! Selects the Newmark-beta method and stores `beta` and `gamma`. The
! balance is written at `t(n+1)`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards.
!
! With `h = dt`, `Initiate(dt)` gives these tangent coefficients.
! In the u-form, `tanmat = (1/(beta h^2), gamma/(beta h), 1)`.
! In the a-form, `tanmat = (1, gamma h, beta h^2)`.
!
! @note
! The u-form needs `beta > 0`. In debug builds, `Initiate` checks it.
! @endnote
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/NewmarkBetaMethod_test_1.F90)
!   same coefficients as `SDAlgorithm2_`
! - [test 2](|classes|SingleSolveSDAlgorithm2/examples/NewmarkBetaMethod_test_2.F90)
!   the form and the force evaluation option are kept

INTERFACE
  MODULE SUBROUTINE obj_NewmarkBetaMethod(obj, beta, gamma, FORM)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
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
!                                                     HHTAlphaMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose the Hilber-Hughes-Taylor alpha method
!
! Selects the Hilber-Hughes-Taylor (HHT) alpha method and stores its
! parameters. The method solves this balance at each step.
!
! `M A(n+1) + (1+alpha) (C V(n+1) + K U(n+1))`
! `- alpha (C Vn + K Un) = F`
!
! The usual range is `-1/3 <= alpha <= 0`. The routine does not check
! it. The method is the generalized-alpha method with `alphaM = 0` and
! `alphaF = -alpha`. These two values are the ones stored in `obj`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/HHTAlphaMethod_test_1.F90)
!   same coefficients as `SDAlgorithm2_`

INTERFACE
  MODULE SUBROUTINE obj_HHTAlphaMethod(obj, alpha, beta, gamma, FORM)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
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
!                                             GeneralizedAlphaMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose the generalized-alpha method
!
! Selects the generalized-alpha method (Chung and Hulbert, 1993) and
! stores its parameters. The method solves this balance at each step.
!
! `M A(n+1-alphaM) + C V(n+1-alphaF) + K U(n+1-alphaF)`
! `= F(n+1-alphaF)`
!
! Here `X(n+1-a) = (1-a) X(n+1) + a X(n)`. So the weights of the
! balance are `massWeight = (alphaM, 1-alphaM)` and
! `dampWeight = fintWeight = (alphaF, 1-alphaF)`.
!
! By default the routine uses the optimal parameters for the spectral
! radius `rhoInf` at infinite frequency. With `rhoInf = 1` there is no
! dissipation. With `rhoInf = 0` the dissipation is maximal.
!
! You can replace `alphaM` or `alphaF` with your own value. If you do
! not give `beta` and `gamma`, the routine computes them from the final
! `alphaM` and `alphaF`. This keeps the method second order accurate.
! With these `beta` and `gamma`, the method is unconditionally stable
! for `alphaM <= alphaF <= 1/2`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards.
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
! @endnote
!
! Formula:
!   $$ \alpha_m = \frac{2\rho_\infty - 1}{\rho_\infty + 1}, \quad
!      \alpha_f = \frac{\rho_\infty}{\rho_\infty + 1} $$
!   $$ \gamma = \frac{1}{2} - \alpha_m + \alpha_f, \quad
!      \beta = \frac{1}{4} (1 - \alpha_m + \alpha_f)^2 $$
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/GeneralizedAlphaMethod_test_1.F90)
!   same coefficients as `SDAlgorithm2_`, states and weights
! - [test 2](|classes|SingleSolveSDAlgorithm2/examples/GeneralizedAlphaMethod_test_2.F90)
!   errors and warnings for unstable parameters in debug builds

INTERFACE
  MODULE SUBROUTINE obj_GeneralizedAlphaMethod(obj, rhoInf, alphaM, &
                                               alphaF, beta, gamma, FORM)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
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
!                                                  CollocationMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose the collocation method
!
! Selects the collocation method and stores its parameters `beta`,
! `gamma` and `theta`. The defaults give the Wilson-theta method.
!
! The method writes the balance at `tn + theta dt`. It uses the Newmark
! relations over the step `theta dt`. Then it interpolates the
! acceleration linearly to `t(n+1)`:
! `A(n+1) = (1 - 1/theta) An + A(n+theta)/theta`. The Newmark relations
! over `dt` give `U(n+1)` and `V(n+1)`.
!
! The unknown belongs to `tn + theta dt`, so the Dirichlet values belong
! to `GetSubstepTime(tn, 1) = tn + theta dt`.
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It does not compute the
! coefficients. Call `Initiate(dt)` afterwards.
!
! @note
! `theta` must not be zero. In debug builds, `Initiate` checks it.
! @endnote
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/CollocationMethod_test_1.F90)
!   same coefficients as `SDAlgorithm2_`

INTERFACE
  MODULE SUBROUTINE obj_CollocationMethod(obj, beta, gamma, theta, FORM)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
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
!                                                      HouboltMethod@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Choose the single-step Houbolt method
!
! Selects the single-step Houbolt method of Chung and Hulbert (1994).
! With `h = dt`, `b = beta1 = (1/2 + gamma1)/2` and
! `g = (1/2 - gamma1)/2`, the method is
!
! `2b M A(n+1) - b M An + (1+b)/(2b) C V(n+1) + (b-1)/(2b) C Vn`
! `  + K U(n+1) = F(n+1)`
!
! `U(n+1) = Un + h Vn + h^2 ((1/2 - b) An + b A(n+1))`
! `V(n+1) = Vn + h (g An + gamma1 A(n+1))`
!
! The parameter `gamma1` does not change the stability. It changes the
! velocity and the acceleration:
!
! - `gamma1 = 3/2` (default) gives the smallest error of the velocity,
!   which is second order accurate. The method is then the same as
!   `GeneralizedAlphaMethod` with `rhoInf = 0`.
! - `gamma1 = 1/2` avoids the overshoot of the velocity. The velocity is
!   then only first order accurate.
!
! @note
! The stored `An` converges to the acceleration divided by `beta1`, with
! first order. So it is the acceleration only for `gamma1 = 3/2`.
! @endnote
!
! The routine first resets the object to its defaults, but it keeps the
! form and the force evaluation option. It stores `gamma1` in `gamma`
! and `beta1` in `beta`. It does not compute the coefficients. Call
! `Initiate(dt)` afterwards. In debug builds the routine checks
! `gamma1 > -1/2`.
!
! Reference: J. Chung and G. M. Hulbert, A family of single-step Houbolt
! time integration algorithms for structural dynamics, Comput. Methods
! Appl. Mech. Engrg. 118 (1994) 1-11.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/HouboltMethod_test_1.F90)
!   same coefficients as `SDAlgorithm2_`

INTERFACE
  MODULE SUBROUTINE obj_HouboltMethod(obj, gamma1, FORM)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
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
!                                                      SetDefinition@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Fill the a-form definition of the method
!
! `Initiate` calls this routine. It fills the definition of one substep
! in the history `[Un, Vn, An, A(n+1)]`, see
! [[AbstractSingleStepSDAlgorithm2_:SetDefinition]].
!
! - The states are the Newmark relations over `h`.
! - The guess of the acceleration is `An`. The guess of the
!   displacement is the Newmark predictor, the displacement for
!   `A(n+1) = 0`. For the single-step Houbolt method it is the
!   displacement for `A(n+1) = An`.
!
! Without a method, the routine allocates nothing, so `Initiate` raises
! an error in debug builds. In debug builds, the routine raises an error
! if `theta` of collocation is zero.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/GeneralizedAlphaMethod_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetDefinition(obj, dt)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object, with its method chosen
    REAL(DFP), INTENT(IN) :: dt
    !! time step size, `dt > 0`
  END SUBROUTINE obj_SetDefinition
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Display the content
!
! Displays the content of [[AbstractSingleStepSDAlgorithm2_]], then the
! parameters `alphaM`, `alphaF`, `beta`, `gamma` and `theta`.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/HouboltMethod_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(IN) :: obj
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
! Resets the parameters to their defaults and calls
! [[AbstractSingleStepSDAlgorithm2_:DEALLOCATE]] of the parent.
! Afterwards no method is chosen.
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/NewmarkBetaMethod_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Import the method and the settings from a toml table
!
! The routine first resets the object. Then it reads `methodName`. Only
! its first four letters count, and case does not matter. The table also
! holds a sub table named after `methodName`. It gives the parameters of
! the method:
!
! - Newmark ("Newmark" or "Trapezoidal"): `beta`, `gamma`
! - HHT-alpha ("HHTAlpha"): `alpha`, `beta`, `gamma`
! - generalized-alpha ("GeneralizedAlpha"): `rhoInf`, `alphaM`,
!   `alphaF`, `beta`, `gamma`
! - collocation ("Collocation"): `beta`, `gamma`, `theta`
! - single-step Houbolt ("Houbolt"): `gamma1`
!
! A missing parameter takes the default of the method routine. Then the
! routine reads `form`, `forceEvaluation` and `dt` with
! [[AbstractSingleStepSDAlgorithm2ImportFromToml]]. The keys are the
! same as those of `SDAlgorithm2_`.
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
! @note
! In debug builds, a missing `methodName` and an unknown one raise an
! error. After an unknown name the routine reads no other key.
! @endnote
!
! Examples
!
! - [test 1](|classes|SingleSolveSDAlgorithm2/examples/ImportFromToml_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(SingleSolveSDAlgorithm2_), INTENT(INOUT) :: obj
    !! algorithm object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

END MODULE SingleSolveSDAlgorithm2_Class
