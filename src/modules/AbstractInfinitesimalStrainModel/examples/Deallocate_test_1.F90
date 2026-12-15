!> author: Shion Shimizu
! date: 2026-11-23
! summary: Deallocate a small strain model
!
! Deallocate removes the default parameters, the name and the
! initiated state. A second call does nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate removes the parameters, the name and the state
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetName("elasticTest")
  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%DEALLOCATE()

  props = obj%GetDefaultProps()
  CALL OK(SIZE(props) .EQ. 0, "Deallocate: no default parameters")
  CALL OK(LEN(obj%GetName()) .EQ. 0, "Deallocate: empty name")
  CALL OK(.NOT. obj%isInitiated(), "Deallocate: not initiated")
END BLOCK

! Test 2: a second call does nothing
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%DEALLOCATE()
  CALL obj%DEALLOCATE()

  props = obj%GetDefaultProps()
  CALL OK(SIZE(props) .EQ. 0, "Deallocate: twice")
END BLOCK
END PROGRAM main
