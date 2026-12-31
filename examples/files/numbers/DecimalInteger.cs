namespace Example.Files;

public static class DecimalInteger
{
    private static bool IsSpace(char character) => character is ' ' or (>= '\t' and <= '\r');

    // Use ASCII digits and fixed signs, regardless of the current culture.
    public static int Parse(string text)
    {
        int start = 0,
            end = text.Length;
        while (start < end && IsSpace(text[start]))
            start++;
        while (start < end && text[end - 1] == '\0')
            end--;
        while (start < end && IsSpace(text[end - 1]))
            end--;

        bool negative = start < end && text[start] == '-';
        if (start < end && (negative || text[start] == '+'))
            start++;
        if (start == end)
            throw new System.FormatException("Expected a decimal integer.");

        long value = 0;
        long limit = negative ? -(long)int.MinValue : int.MaxValue;
        for (int index = start; index < end; index++)
        {
            int digit = text[index] - '0';
            if ((uint)digit > 9)
                throw new System.FormatException("Expected a decimal integer.");
            if (value <= limit)
                value = value * 10 + digit;
        }
        if (value > limit)
            throw new System.OverflowException("The integer does not fit in Int32.");
        return (int)(negative ? -value : value);
    }
}
