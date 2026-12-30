UCLASS(Abstract)
class AWeaponBase : AActor
{
	UPROPERTY(DefaultComponent)
	float Damage = 10.0f;

	UPROPERTY()
	int AmmoCount = 30;

	UFUNCTION(BlueprintOverride)
	void BeginPlay()
	{
		AmmoCount = AmmoCount + 1;
	}

	void Fire()
	{
		if (AmmoCount > 0)
		{
			AmmoCount = AmmoCount - 1;
		}
		else
		{
			Reload();
		}
	}

	void Reload()
	{
		AmmoCount = 30;
	}
};
