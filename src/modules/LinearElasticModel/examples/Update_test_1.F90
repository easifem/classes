!> author: Shion Shimizu
! date: 2026-11-25
! summary: Stress update of the linear elastic model
!
! stress = stress0 + Ce (strain - strain0), D = Ce, and the update is
! elastic.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: uniaxial strain increment from a given stress
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: props(2), strain0(6), strain(6), stress0(6), stress(6), &
               D(6, 6), Ce(6, 6), plastic0(0), plastic(0), internal0(0), &
               internal(0)
  INTEGER(I4B) :: info

  props = [100.0_DFP, 60.0_DFP]
  strain0 = math%zero
  strain = [1.0E-3_DFP, math%zero, math%zero, math%zero, math%zero, math%zero]
  stress0 = [math%minus_one, math%minus_one, math%minus_one, math%zero, &
             math%zero, math%zero]

  CALL obj%Update(props=props, strain0=strain0, strain=strain, &
                  stress0=stress0, plasticStrain0=plastic0, &
                  internal0=internal0, stress=stress, &
                  plasticStrain=plastic, internal=internal, D=D, info=info)
  CALL obj%GetElasticTangent(props=props, Ce=Ce)

  CALL OK(info .EQ. TypeInfinitesimalStrainModelOpt%elastic, &
          "Update: elastic")
  ! sigma11 = -1 + (K + 4G/3) 1e-3 = -1 + 0.18
  CALL OK(ABS(stress(1) + 0.82_DFP) .LT. tol, "Update: stress 11")
  ! sigma22 = -1 + (K - 2G/3) 1e-3 = -1 + 0.06
  CALL OK(ABS(stress(2) + 0.94_DFP) .LT. tol, "Update: stress 22")
  CALL OK(MAXVAL(ABS(D - Ce)) .LT. tol, "Update: D is the tangent")
END BLOCK
END PROGRAM main
