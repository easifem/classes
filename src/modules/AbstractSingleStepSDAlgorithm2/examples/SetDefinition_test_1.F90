!> author: Shion Shimizu
! date: 2026-12-28
! summary: An object of the parent type AbstractSingleStepSDAlgorithm2_
!
! The parent type is concrete, so a program can declare an object of
! it. The object has no method.
!
!- Test 1: a new object: no method, form "U", force evaluation "I", no
!  substep, not initiated.
!- Test 2: in a debug build, Initiate raises one error, because
!  SetDefinition of the parent allocates nothing. The object stays not
!  initiated and has no coefficients.
!- Test 3: ImportFromToml1 of the parent reads form and
!  forceEvaluation. Without dt the object is not initiated.
!- Test 4: in a debug build, ImportFromToml1 with dt calls Initiate,
!  which raises one error.
!- Test 5: SetForm, SetForceEvaluation and DEALLOCATE.
!- Test 6: AllocateCoefficients(2) gives the sizes for two substeps.

PROGRAM main
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
#ifdef DEBUG_VER
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
#endif
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(AbstractSingleStepSDAlgorithm2_) :: obj
TYPE(toml_table) :: table
#ifdef DEBUG_VER
TYPE(toml_table) :: table2
INTEGER(I4B) :: nerr
#endif

! Test 1: a new object
CALL OK(LEN_TRIM(obj%name) .EQ. 0, "new object: no method")
CALL OK(obj%GetForm() .EQ. "U", "new object: form U")
CALL OK(obj%GetForceEvaluation() .EQ. "I", "new object: force I")
CALL OK(obj%GetTotalSubstep() .EQ. 0, "new object: no substep")
CALL OK(.NOT. obj%IsInitiated(), "new object: not initiated")

#ifdef DEBUG_VER
! Test 2: Initiate without a method
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(0.1_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "Initiate: one error in debug")
CALL OK(.NOT. obj%IsInitiated(), "Initiate: not initiated")
CALL OK(.NOT. ALLOCATED(obj%tanmat), "Initiate: no coefficients")
CALL e%SetStopOnError(math%yes)
CALL e%SetQuietMode(math%no)
#endif

! Test 3: ImportFromToml1 of the parent, without dt
CALL set_value(table, "form", "A")
CALL set_value(table, "forceEvaluation", "evaluate")
CALL obj%ImportFromToml(table=table)
CALL OK(obj%GetForm() .EQ. "A", "ImportFromToml: form A")
CALL OK(obj%GetForceEvaluation() .EQ. "E", "ImportFromToml: force E")
CALL OK(.NOT. obj%IsInitiated(), "ImportFromToml: not initiated")

#ifdef DEBUG_VER
! Test 4: ImportFromToml1 of the parent, with dt
CALL set_value(table2, "dt", 0.1_DFP)
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%ImportFromToml(table=table2)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "ImportFromToml with dt: one error in debug")
CALL OK(.NOT. obj%IsInitiated(), "ImportFromToml with dt: not initiated")
CALL e%SetStopOnError(math%yes)
CALL e%SetQuietMode(math%no)
#endif

! Test 5: SetForm, SetForceEvaluation and DEALLOCATE
CALL obj%SetForm("u")
CALL OK(obj%GetForm() .EQ. "U", "SetForm('u'): form U")
CALL obj%SetForm("A")
CALL obj%SetForceEvaluation("evaluate")
CALL obj%DEALLOCATE()
CALL OK(obj%GetForm() .EQ. "U", "DEALLOCATE: form U")
CALL OK(obj%GetForceEvaluation() .EQ. "I", "DEALLOCATE: force I")

! Test 6: AllocateCoefficients
CALL obj%AllocateCoefficients(2)
CALL OK(obj%GetTotalSubstep() .EQ. 2, "AllocateCoefficients: 2 substeps")
CALL OK(ALL(SHAPE(obj%tanmat) .EQ. [3, 2]), "tanmat is (3, 2)")
CALL OK(ALL(SHAPE(obj%rhs) .EQ. [3, 5, 2]), "rhs is (3, nhist+K, K)")
CALL OK(ALL(SHAPE(obj%stateDis) .EQ. [5, 2]), "stateDis is (nhist+K, K)")
CALL OK(LBOUND(obj%massWeight, 1) .EQ. 0 .AND. &
        UBOUND(obj%massWeight, 1) .EQ. 2, "massWeight is (0:K, K)")
CALL OK(SIZE(obj%dis) .EQ. 5, "dis has nhist+K entries")

END PROGRAM main
