!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Export and Import of the four elastoplastic models
!
! The test writes one model of each kind to Export_test_1.h5 and reads it
! into a second model of the same kind. Each second model has other data
! first, which Import must replace.
!
! - von Mises: a linear elastic model, a name, the names of the
!   properties, the plane strain flag and the initiated flag,
! - Drucker-Prager: the option `mohrCoulombMatch = innerCone`,
! - Mohr-Coulomb: a linear elastic model and the default parameters,
! - Cam-Clay: no elastic model; the options `original`, `constantShear`
!   and a given preconsolidation pressure.
!
! For each pair the test compares the name, the default parameters, the
! inputs (names, names of properties, required), the flags, and the
! parameters that PropsFromInput gives from the same input values. The
! last check depends on the plastic options. For Cam-Clay it also
! compares the yield function, which depends on the yield type.

PROGRAM main
USE AbstractAdditiveElastoPlasticModel_Class, ONLY: &
  AbstractAdditiveElastoPlasticModel_
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE AdditiveVonMisesModel_Class, ONLY: AdditiveVonMisesModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(HDF5File_) :: hdf5
TYPE(LinearElasticModel_) :: linear
TYPE(AdditiveVonMisesModel_) :: vm, vm2
TYPE(AdditiveDruckerPragerModel_) :: dp, dp2
TYPE(AdditiveMohrCoulombModel_) :: mc, mc2
TYPE(AdditiveCamClayModel_) :: cc, cc2
REAL(DFP) :: stress(6), internal(20)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

CALL linear%SetElasticParam(youngsModulus=200.0_DFP, poissonRatio=0.3_DFP)

CALL vm%SetName("steel")
CALL vm%SetElasticModel(linear)
CALL vm%SetParam(yieldStress=250.0_DFP, isoHardening=10.0_DFP)
DO ii = 1, vm%GetTotalInputs()
  CALL vm%SetInputPropName(indx=ii, name="p_"//vm%GetInputName(ii))
END DO
CALL vm%SetPlaneStrain(math%yes)
CALL vm%SetIsInitiated(math%yes)

CALL dp%SetElasticModel(linear)
CALL dp%SetAngleParam(cohesion=10.0_DFP, frictionAngle=30.0_DFP, &
                      dilatancyAngle=10.0_DFP, matchType="innerCone")

CALL mc%SetElasticModel(linear)
CALL mc%SetParam(cohesion=5.0_DFP, frictionAngle=25.0_DFP)

CALL cc%SetParam(yieldType="original", compressionIndex=0.2_DFP, &
                 swellingIndex=0.05_DFP, M=1.2_DFP, voidRatio=0.8_DFP, &
                 referencePressure=100.0_DFP, elasticity="constantShear", &
                 shearModulus=5000.0_DFP, &
                 preconsolidationPressure=200.0_DFP)

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL vm%Export(hdf5=hdf5, group="/vm")
CALL dp%Export(hdf5=hdf5, group="/dp")
CALL mc%Export(hdf5=hdf5, group="/mc")
CALL cc%Export(hdf5=hdf5, group="/cc")
CALL hdf5%DEALLOCATE()

! other data, which Import must replace
CALL vm2%SetName("old")
CALL dp2%SetElasticModel(linear)
CALL dp2%SetParam(cohesion=1.0_DFP, eta=0.5_DFP, etaBar=0.1_DFP, &
                  xi=0.8_DFP)
CALL mc2%SetPlaneStress(math%yes)
CALL cc2%SetParam(yieldType="modified", compressionIndex=0.3_DFP, &
                  swellingIndex=0.03_DFP, M=1.0_DFP, voidRatio=1.0_DFP, &
                  referencePressure=50.0_DFP)

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL vm2%IMPORT(hdf5=hdf5, group="/vm")
CALL dp2%IMPORT(hdf5=hdf5, group="/dp")
CALL mc2%IMPORT(hdf5=hdf5, group="/mc")
CALL cc2%IMPORT(hdf5=hdf5, group="/cc")
CALL hdf5%DEALLOCATE()

CALL CheckSame(vm, vm2, "vonMises")
CALL OK(vm2%GetName() .EQ. "steel", "vonMises: name")
CALL OK(vm2%GetInputPropName(1_I4B) .EQ. "p_"//vm%GetInputName(1_I4B), &
        "vonMises: name of the property of input 1")
CALL OK(vm2%IsPlaneStrain() .AND. vm2%IsInitiated(), "vonMises: flags")

CALL CheckSame(dp, dp2, "druckerPrager")
CALL CheckSame(mc, mc2, "mohrCoulomb")
CALL OK(.NOT. mc2%IsPlaneStress(), "mohrCoulomb: plane stress replaced")

CALL CheckSame(cc, cc2, "camClay")
CALL OK(.NOT. cc2%UsesElasticModel(), "camClay: no elastic model")
stress = [-150.0_DFP, -100.0_DFP, -100.0_DFP, 20.0_DFP, 0.0_DFP, 0.0_DFP]
internal = 0.0_DFP
internal(2) = 200.0_DFP
CALL OK(ABS(cc2%GetYieldFunction(props=cc2%GetDefaultProps(), &
                                 stress=stress, internal=internal) - &
            cc%GetYieldFunction(props=cc%GetDefaultProps(), &
                                stress=stress, internal=internal)) &
        .LT. tol, "camClay: yield function of the original yield type")

CALL linear%DEALLOCATE()
CALL vm%DEALLOCATE()
CALL vm2%DEALLOCATE()
CALL dp%DEALLOCATE()
CALL dp2%DEALLOCATE()
CALL mc%DEALLOCATE()
CALL mc2%DEALLOCATE()
CALL cc%DEALLOCATE()
CALL cc2%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                   CheckSame
!----------------------------------------------------------------------------

! Compares the model a with the model b read from the file
SUBROUTINE CheckSame(a, b, label)
  CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: a, b
  CHARACTER(*), INTENT(IN) :: label

  REAL(DFP), ALLOCATABLE :: pa(:), pb(:), vals(:)
  LOGICAL(LGT), ALLOCATABLE :: isGiven(:)
  LOGICAL(LGT) :: isok, isokA, isokB
  INTEGER(I4B) :: jj, n

  CALL OK(a%GetName() .EQ. b%GetName(), label//": name")
  CALL OK(a%UsesElasticModel() .EQV. b%UsesElasticModel() .AND. &
          a%GetElasticPropsSize() .EQ. b%GetElasticPropsSize() .AND. &
          a%GetElasticityType() .EQ. b%GetElasticityType(), &
          label//": elastic model")

  pa = a%GetDefaultProps()
  pb = b%GetDefaultProps()
  isok = SIZE(pa) .EQ. SIZE(pb) .AND. SIZE(pa) .GT. 0
  IF (isok) isok = ALL(ABS(pa - pb) .LT. tol)
  CALL OK(isok, label//": default parameters")

  n = a%GetTotalInputs()
  isok = n .EQ. b%GetTotalInputs() .AND. n .GT. 0
  IF (isok) THEN
    DO jj = 1, n
      isok = isok .AND. a%GetInputName(jj) .EQ. b%GetInputName(jj) .AND. &
             a%GetInputPropName(jj) .EQ. b%GetInputPropName(jj) .AND. &
             (a%IsInputRequired(jj) .EQV. b%IsInputRequired(jj))
    END DO
  END IF
  CALL OK(isok, label//": inputs")

  CALL OK((a%IsPlaneStrain() .EQV. b%IsPlaneStrain()) .AND. &
          (a%IsPlaneStress() .EQV. b%IsPlaneStress()) .AND. &
          (a%IsInitiated() .EQV. b%IsInitiated()), label//": flags")

  ! the same input values must give the same parameters
  ALLOCATE (vals(a%GetTotalInputValues()), isGiven(n))
  vals = [(1.0_DFP + 0.1_DFP * jj, jj=1, SIZE(vals))]
  isGiven = math%yes
  pa = 0.0_DFP
  pb = 0.0_DFP
  CALL a%PropsFromInput(vals=vals, isGiven=isGiven, props=pa, isok=isokA)
  CALL b%PropsFromInput(vals=vals, isGiven=isGiven, props=pb, isok=isokB)
  CALL OK((isokA .EQV. isokB) .AND. ALL(ABS(pa - pb) .LT. tol), &
          label//": parameters from the inputs")
END SUBROUTINE CheckSame

END PROGRAM main
