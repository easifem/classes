!> author: Shion Shimizu
! date: 2026-12-18
! summary: Deallocate frees the properties that AddMaterial allocated
!
! AddMaterial allocates a new UserFunction_ for each property, so the
! material owns it. Deallocate must free these functions, not only
! clean them and drop the pointers.
!
! The test adds 25 properties (more than the first storage of 20, so
! ExpandMatProps runs too), deallocates, and repeats this many times.
! After each Deallocate no property is left and the material can be
! used again. Run it with valgrind to see that no UserFunction_ leaks:
!
! `valgrind --leak-check=full ./Deallocate_test_3`

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

INTEGER(I4B), PARAMETER :: nprop = 25, ncycle = 200
TYPE(TestMaterial_) :: obj
CLASS(UserFunction_), POINTER :: func
INTEGER(I4B) :: ii, jj
LOGICAL(LGT) :: isok, isPresent, isFound

CALL e%SetQuietMode(math%yes)

isPresent = .FALSE.
isFound = .TRUE.

DO ii = 1, ncycle
  CALL AbstractMaterialInitiate(obj, name="steel")
  DO jj = 1, nprop
    CALL obj%AddMaterial(name="p"//ToString(jj))
  END DO

  func => obj%GetMaterialPointer("p"//ToString(nprop))
  isFound = isFound .AND. ASSOCIATED(func)
  func => NULL()

  CALL obj%DEALLOCATE()

  DO jj = 1, nprop
    isPresent = isPresent .OR. obj%IsMaterialPresent("p"//ToString(jj))
  END DO
END DO

! Test 1: each property was there before Deallocate
CALL OK(isFound, "properties are added")

! Test 2: no property is left after Deallocate
CALL OK(.NOT. isPresent, "no property after Deallocate")

! Test 3: the material can be used again
CALL AbstractMaterialInitiate(obj, name="steel")
CALL obj%AddMaterial(name="density")
isok = obj%IsMaterialPresent("density")
CALL OK(isok, "used again after Deallocate")

CALL obj%DEALLOCATE()

END PROGRAM main
