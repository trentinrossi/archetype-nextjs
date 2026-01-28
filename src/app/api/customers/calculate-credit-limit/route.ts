import { NextRequest, NextResponse } from 'next/server';
import { forwardAuthRequest, handleAuthApiResponse } from '@/lib/auth-middleware';

export async function POST(request: NextRequest) {
  try {
    const { searchParams } = new URL(request.url);
    const customerAge = searchParams.get('customerAge');
    const annualIncome = searchParams.get('annualIncome');
    const creditScore = searchParams.get('creditScore');
    
    if (!customerAge || !annualIncome || !creditScore) {
      return NextResponse.json(
        { error: 'Missing required parameters: customerAge, annualIncome, creditScore' },
        { status: 400 }
      );
    }
    
    const url = `/api/customers/calculate-credit-limit?customerAge=${customerAge}&annualIncome=${annualIncome}&creditScore=${creditScore}`;
    const response = await forwardAuthRequest(url, 'POST', request);
    const result = await handleAuthApiResponse(response);
    return NextResponse.json(result.data, { status: result.status });
  } catch (error) {
    console.error('Error calculating credit limit:', error);
    return NextResponse.json({ error: 'Failed to calculate credit limit' }, { status: 500 });
  }
}
