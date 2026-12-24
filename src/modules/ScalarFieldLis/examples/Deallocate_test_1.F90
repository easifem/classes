!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate a LIS scalar field
!
! DEALLOCATE destroys the LIS vector and then deallocates the data of
! the node field. Afterwards the field is not initiated, lis_ptr is
! zero, and the field can be initiated again. DEALLOCATE of an empty
! field does nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE lis, ONLY: LIS_TRUE
USE lis, ONLY: lis_vector_is_null
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ScalarFieldLis_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: the field is empty after DEALLOCATE
BLOCK
  CALL u%DEALLOCATE()
  CALL OK(.NOT. u%IsInitiated(), "DEALLOCATE: not initiated")
  CALL OK(lis_vector_is_null(u%lis_ptr) .EQ. LIS_TRUE, &
          "DEALLOCATE: lis_ptr is null")
  CALL OK(u%SIZE() .EQ. 0, "DEALLOCATE: Size = 0")
END BLOCK

! Test 2: DEALLOCATE of an empty field does nothing
BLOCK
  CALL u%DEALLOCATE()
  CALL OK(.NOT. u%IsInitiated(), "DEALLOCATE twice: not initiated")
  CALL OK(lis_vector_is_null(u%lis_ptr) .EQ. LIS_TRUE, &
          "DEALLOCATE twice: lis_ptr is null")
END BLOCK

! Test 3: the field can be initiated again and used
BLOCK
  REAL(DFP) :: found(6)
  INTEGER(I4B) :: tsize

  CALL u%Initiate(NAME="u", engine="LIS_OMP", fedof=fedof, &
                  geofedof=geofedof)
  CALL OK(u%IsInitiated(), "Initiate again: IsInitiated")
  CALL OK(u%SIZE() .EQ. 6, "Initiate again: Size")

  CALL u%SetAll(VALUE=3.0_DFP)
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - 3.0_DFP) .LT. tol), "Initiate again: values")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
