!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a LIS space-time scalar field
!
! Deallocate destroys the LIS vector and then deallocates the data of
! STScalarField_.
!
! The tests check:
!
! - the field is no longer initiated,
! - lis_ptr is reset to 0,
! - the field can be initiated again and has a new LIS vector.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: LIS_TRUE
USE lis, ONLY: lis_vector_is_null
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE STScalarFieldLis_Class, ONLY: STScalarFieldLis_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "STScalarFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STScalarFieldLis_) :: u, v
REAL(DFP) :: found(12)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
CALL v%Initiate(NAME="v", engine="LIS_OMP", fedof=fedof, &
                geofedof=geofedof, timefedof=timefedof)

CALL v%DEALLOCATE()

! Test 1: the field is no longer initiated
BLOCK
  CALL OK(.NOT. v%IsInitiated(), "Deallocate: not initiated")
END BLOCK

! Test 2: lis_ptr is reset
BLOCK
  CALL OK(lis_vector_is_null(v%lis_ptr) .EQ. LIS_TRUE, &
          "Deallocate: lis_ptr is null")
END BLOCK

! Test 3: initiate again
BLOCK
  CALL v%Initiate(NAME="v", engine="LIS_OMP", fedof=fedof, &
                  geofedof=geofedof, timefedof=timefedof)
  CALL OK(v%IsInitiated() .AND. &
          lis_vector_is_null(v%lis_ptr) .EQ. LIS_FALSE, &
          "Deallocate: initiate again")
  CALL v%SetAll(VALUE=3.0_DFP)
  CALL v%GetMultiple(istart=1, iend=12, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - 3.0_DFP) .LT. tol), &
          "Deallocate: new LIS vector works")
END BLOCK

CALL v%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
