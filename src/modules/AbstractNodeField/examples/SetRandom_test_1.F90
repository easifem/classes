!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Set random values in a node field
!
! SetRandom fills all the values with random numbers in [lower, upper).
! u is a ScalarField_ with 6 values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractNodeField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
REAL(DFP) :: a(6), b(6)
INTEGER(I4B) :: tsize, nseed, ii
INTEGER, ALLOCATABLE :: seed(:)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

CALL RANDOM_SEED(SIZE=nseed)
ALLOCATE (seed(nseed))
seed = [(1234 + 37 * ii, ii=1, nseed)]
CALL RANDOM_SEED(PUT=seed)

! Test 1: default range [0, 1), all the values are set
CALL u%SetAll(VALUE=-10.0_DFP)
CALL u%SetRandom()
CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=a, tsize=tsize)
CALL OK(tsize .EQ. 6, "number of values")
CALL OK(ALL(a .GE. 0.0_DFP) .AND. ALL(a .LT. 1.0_DFP), "values in [0, 1)")
CALL OK(MAXVAL(a) - MINVAL(a) .GT. tol, "values are different")

! Test 2: a second call gives other values
CALL u%SetRandom()
CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=b, tsize=tsize)
CALL OK(ANY(ABS(a - b) .GT. tol), "second call: other values")

! Test 3: same seed and range [-3, 5), the values are -3 + 8 * a
CALL RANDOM_SEED(PUT=seed)
CALL u%SetRandom(lower=-3.0_DFP, upper=5.0_DFP)
CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=b, tsize=tsize)
CALL OK(ALL(ABS(b - (-3.0_DFP + 8.0_DFP * a)) .LT. tol), &
        "lower and upper, same seed")

! Test 4: only lower, range [0.5, 1)
CALL RANDOM_SEED(PUT=seed)
CALL u%SetRandom(lower=0.5_DFP)
CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=b, tsize=tsize)
CALL OK(ALL(ABS(b - (0.5_DFP + 0.5_DFP * a)) .LT. tol), "only lower")

! Test 5: only upper, range [0, 4)
CALL RANDOM_SEED(PUT=seed)
CALL u%SetRandom(upper=4.0_DFP)
CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=b, tsize=tsize)
CALL OK(ALL(ABS(b - 4.0_DFP * a) .LT. tol), "only upper")

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
