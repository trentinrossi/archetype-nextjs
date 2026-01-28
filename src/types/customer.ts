export interface Customer {
  customerNumber: string;
  customerName: string;
  customerAddress: string;
  customerPhone: string;
  customerCreditLimit: number;
  customerAge?: number;
  annualIncome?: number;
  creditScore?: number;
  createdAt?: string;
  updatedAt?: string;
}

export interface CreateCustomerRequest {
  customerNumber: string;
  customerName: string;
  customerAddress: string;
  customerPhone: string;
  customerCreditLimit?: number;
  customerAge?: number;
  annualIncome?: number;
  creditScore?: number;
}

export interface UpdateCustomerRequest {
  customerName?: string;
  customerAddress?: string;
  customerPhone?: string;
  customerCreditLimit?: number;
  customerAge?: number;
  annualIncome?: number;
  creditScore?: number;
}

export interface CalculateCreditLimitRequest {
  customerAge: number;
  annualIncome: number;
  creditScore: number;
}
