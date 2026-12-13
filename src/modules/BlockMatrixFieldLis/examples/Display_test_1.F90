!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a LIS block matrix field
!
! Display prints the content of the matrix field. With the LIS_OMP
! engine it also prints whether lis_ia and lis_ja are allocated.
! The output goes to a scratch file; the test reads it back and looks
! for the lines "lis_ia ALLOCATED" and "lis_ja ALLOCATED".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u
TYPE(BlockMatrixFieldLis_) :: obj

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

! Test 1: Display reports the LIS arrays
BLOCK
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL(LGT) :: hasIA, hasJA

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="obj", unitNo=unitNo)
  REWIND (unitNo)

  hasIA = .FALSE.
  hasJA = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "lis_ia ALLOCATED") .GT. 0) hasIA = .TRUE.
    IF (INDEX(line, "lis_ja ALLOCATED") .GT. 0) hasJA = .TRUE.
  END DO readLoop
  CLOSE (unitNo)

  CALL OK(hasIA, "Display: lis_ia ALLOCATED")
  CALL OK(hasJA, "Display: lis_ja ALLOCATED")
END BLOCK

CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()
END PROGRAM main
