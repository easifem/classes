!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Reset the data common to all fields
!
! AbstractFieldDeallocate resets the data of AbstractField_ to the
! default values. The child classes call it from their own Deallocate
! method. ScalarField_ is the concrete field; only its common data is
! initiated here, so AbstractFieldDeallocate is called directly.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ScalarField_) :: x

CALL e%SetQuietMode(math%yes)

CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                           fieldType=TypeField%constant, comm=2, &
                           local_n=5, global_n=7)

! Test 1: all common data is back to the defaults
BLOCK
  CALL AbstractFieldDeallocate(x)
  CALL OK(.NOT. x%IsInitiated(), "Deallocate: not initiated")
  CALL OK(LEN(x%GetName()) .EQ. 0, "Deallocate: empty name")
  CALL OK(LEN(x%GetEngineName()) .EQ. 0, "Deallocate: empty engine")
  CALL OK(x%GetFieldType() .EQ. TypeField%normal, &
          "Deallocate: fieldType normal")
  CALL OK(.NOT. x%IsConstant(), "Deallocate: not constant")
  CALL OK(x%GetComm() .EQ. 0, "Deallocate: comm")
  CALL OK(x%GetMyRank() .EQ. 0, "Deallocate: myRank")
  CALL OK(x%GetNumProcs() .EQ. 1, "Deallocate: numProcs")
  CALL OK(x%GetLocal_n() .EQ. 0, "Deallocate: local_n")
  CALL OK(x%GetGlobal_n() .EQ. 0, "Deallocate: global_n")
END BLOCK

! Test 2: the field can be initiated again
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="w", engine="NATIVE_SERIAL")
  CALL OK(x%IsInitiated(), "Deallocate: initiate again")
  CALL OK(x%GetName() .EQ. "w", "Deallocate: new name")
END BLOCK

! Test 3: deallocate twice is allowed
BLOCK
  CALL AbstractFieldDeallocate(x)
  CALL AbstractFieldDeallocate(x)
  CALL OK(.NOT. x%IsInitiated(), "Deallocate: twice")
END BLOCK
END PROGRAM main
