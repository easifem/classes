!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get whether the FEDOF is a broken space
!
! GetIsBrokenSpace returns the value of isBrokenSpace given to Initiate.
! The default is false. Deallocate resets it to false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
TYPE(FEDOF_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')

! Test 1: a new FEDOF is not broken
BLOCK
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "not broken before Initiate")
END BLOCK

! Test 2: default of Initiate is a continuous space
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="HIER", &
                    order=2, dom=dom)
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "default is not broken")
END BLOCK

! Test 3: isBrokenSpace true
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="HIER", &
                    isBrokenSpace=math%yes, order=2, dom=dom)
  CALL OK(obj%GetIsBrokenSpace(), "isBrokenSpace true")
END BLOCK

! Test 4: isBrokenSpace false after a broken space
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="HIER", &
                    isBrokenSpace=math%no, order=2, dom=dom)
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "isBrokenSpace false")
END BLOCK

! Test 5: Deallocate resets the value
BLOCK
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="HIER", &
                    isBrokenSpace=math%yes, order=1, dom=dom)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "not broken after Deallocate")
END BLOCK

CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
