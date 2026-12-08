// Calculate Euler’s totient function ϕ(m) (improved).
// See problem P34 for the definition of Euler’s totient function. If the list of the prime factors of a number m is known in the form of problem P36 then the function ϕ(m) can be efficiently calculated as follows: Let [[p_1, m_1], [p_2, m_2], [p_3, m_3], ...] be the list of prime factors (and their multiplicities) of a given number m. Then ϕ(m) can be calculated with the following formula: ϕ(m)=(p_1 - 1) * p_1^(m_1 - 1) * (p_2 - 1) * p_2^(m_2 - 1) * (p_3 - 1) * p_3^(m_3 - 1) * ... 
// Note that a^b stands for the bth power of a.

@main def p37(): Unit = {}
