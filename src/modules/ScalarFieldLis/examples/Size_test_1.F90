!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Size of a LIS scalar field
!
! Size returns local_n, the number of values stored on this process.
! For a serial field it is the total number of DOFs of fedof (six
! here). The argument dims is not used.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ScalarFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: one value for each DOF
CALL OK(u%SIZE() .EQ. 6, "Size")
CALL OK(u%SIZE() .EQ. fedof%GetTotalDOF(), "Size = total DOF")

! Test 2: dims does not change the result
CALL OK(u%SIZE(dims=1) .EQ. 6, "Size(dims=1)")
CALL OK(u%SIZE(dims=2) .EQ. 6, "Size(dims=2)")

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main
