class UMathUtil
{
	UFUNCTION()
	int Add(int A, int B = 1)
	{
		return A + B;
	}

	UMathUtil opAdd(const UMathUtil Other) const
	{
		return this;
	}

	void UseLambda()
	{
		auto Square = [](int X) { return X * X; };
	}
};
