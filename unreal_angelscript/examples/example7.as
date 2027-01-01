class UBaseWidget
{
	virtual void Draw()
	{
	}
};

class UDerivedWidget : public UBaseWidget
{
	UFUNCTION(BlueprintOverride)
	void Draw() override
	{
	}
};
