!> author: Shion Shimizu
! date: 2026-11-26
! summary: Stress update of an orthotropic model
!
! stress = stress0 + Ce (strain - strain0) with the orthotropic tangent,
! and D = Ce. A stress along x alone gives the strains of the engineering
! constants.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                   0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                   20.0_DFP, 10.0_DFP, 15.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: the strains of a stress along x alone
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: strain0(6), strain(6), stress0(6), stress(6), D(6, 6), &
               Ce(6, 6), plastic0(0), plastic(0), internal0(0), &
               internal(0)
  INTEGER(I4B) :: info

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)

  ! eps_x = 1 / E_x, eps_y = -nu_xy / E_x, eps_z = -nu_xz / E_x
  strain0 = math%zero
  strain = [math%one / cons(1), -cons(4) / cons(1), -cons(5) / cons(1), &
            math%zero, math%zero, math%zero]
  stress0 = math%zero

  CALL obj%Update(props=cons, strain0=strain0, strain=strain, &
                  stress0=stress0, plasticStrain0=plastic0, &
                  internal0=internal0, stress=stress, &
                  plasticStrain=plastic, internal=internal, D=D, info=info)
  CALL obj%GetElasticTangent(props=cons, Ce=Ce)

  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic, &
          "Update: elastic")
  CALL OK(MAXVAL(ABS(stress - [math%one, math%zero, math%zero, &
                               math%zero, math%zero, math%zero])) &
          .LT. tol, "Update: unit stress along x")
  CALL OK(MAXVAL(ABS(D - Ce)) .LT. tol, "Update: D is the tangent")
END BLOCK
END PROGRAM main
