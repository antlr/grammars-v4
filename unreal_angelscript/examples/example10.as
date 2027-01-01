class UExpressionUtil
{
	TArray<int> Values;

	int PickValue(bool bCondition)
	{
		return bCondition ? 1 : 2;
	}

	int BitOps(int A, int B)
	{
		return (A & B) | (A ^ B);
	}

	void InitArray()
	{
		Values = {1, 2, 3};
	}
};
