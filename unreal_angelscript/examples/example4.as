class ULoopUtil
{
	int SumToN(int N)
	{
		int Total = 0;
		for (int i = 0; i < N; i++)
		{
			Total = Total + i;
		}
		return Total;
	}

	void CountDown(int Start)
	{
		int Current = Start;
		while (Current > 0)
		{
			Current = Current - 1;
		}
	}

	void DoWhileExample()
	{
		int Count = 0;
		do
		{
			Count++;
		}
		while (Count < 5);
	}
};
