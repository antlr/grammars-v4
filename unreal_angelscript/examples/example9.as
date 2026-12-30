class UControlFlowUtil
{
	void RunLoop()
	{
		for (int i = 0; i < 10; i++)
		{
			if (i == 5)
			{
				break;
			}
			if (i == 2)
			{
				continue;
			}
		}

		goto Done;

	Done:
		return;
	}
};
