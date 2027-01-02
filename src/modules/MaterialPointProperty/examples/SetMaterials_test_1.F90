!> author: Shion Shimizu
! date: 2027-01-01
! summary: SetMaterials reads the models of the solid materials
!
! Solid 1 has a function of space, solid 2 only constants.
!
! - The object knows two materials, but it has no field yet.
! - A second call replaces the materials of the first call.
! - A property that depends on time is a configuration error in a debug
!   build. A release build does not check it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MaterialPointProperty_Class, ONLY: MaterialPointProperty_
USE SolidMaterial_Class, ONLY: SolidMaterial_
USE SolidMaterial_Class, ONLY: SolidMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: nmsg = 1
#else
INTEGER(I4B), PARAMETER :: nmsg = 0
#endif

CHARACTER(*), PARAMETER :: tomlFile = "MaterialPointProperty_test.toml"
TYPE(SolidMaterial_), TARGET :: solid1, solid2, solid3
TYPE(SolidMaterialPointer_) :: mats(2)
TYPE(MaterialPointProperty_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL solid1%ImportFromToml(tomlName="varying", filename=tomlFile)
CALL solid2%ImportFromToml(tomlName="plastic", filename=tomlFile)
CALL solid3%ImportFromToml(tomlName="timeE", filename=tomlFile)
mats(1)%ptr => solid1
mats(2)%ptr => solid2

! Test 1: two materials
CALL obj%SetMaterials(materials=mats, medium=1)
CALL OK(obj%GetTotalMaterials() .EQ. 2, "two materials")
CALL OK(.NOT. obj%IsInitiated(), "no field before EvaluateProps")
CALL OK(obj%IsVarying(1) .AND. .NOT. obj%IsVarying(2), &
        "only solid 1 has a function of space")

! Test 2: a second call
CALL obj%SetMaterials(materials=mats(2:2), medium=1)
CALL OK(obj%GetTotalMaterials() .EQ. 1 .AND. .NOT. obj%IsVarying(), &
        "a second call replaces the materials")

! Test 3: a function of time
mats(1)%ptr => solid3
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%SetMaterials(materials=mats, medium=1)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + nmsg, &
        "a function of time: error in a debug build")
CALL e%SetStopOnError(math%yes)
END PROGRAM main
