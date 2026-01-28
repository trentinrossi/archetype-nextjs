import { Customer, CreateCustomerRequest, UpdateCustomerRequest, CalculateCreditLimitRequest } from '@/types/customer';

const API_BASE_URL = '/api';

class CustomerService {
  private getAuthHeaders(): Record<string, string> {
    const token = localStorage.getItem('access_token');
    return {
      'Content-Type': 'application/json',
      ...(token && { Authorization: `Bearer ${token}` }),
    };
  }

  async getCustomers(page: number = 0, size: number = 20, sort?: string): Promise<{ content: Customer[]; totalElements: number; totalPages: number }> {
    let url = `${API_BASE_URL}/customers?page=${page}&size=${size}`;
    if (sort) {
      url += `&sort=${sort}`;
    }
    
    const response = await fetch(url, {
      method: 'GET',
      headers: this.getAuthHeaders(),
    });
    if (!response.ok) {
      throw new Error('Failed to fetch customers');
    }
    return response.json();
  }

  async getCustomerByNumber(customerNumber: string): Promise<Customer> {
    const response = await fetch(`${API_BASE_URL}/customers/${customerNumber}`, {
      method: 'GET',
      headers: this.getAuthHeaders(),
    });
    if (!response.ok) {
      if (response.status === 404) {
        throw new Error('CUSTOMER NUMBER NOT FOUND');
      }
      throw new Error('Failed to fetch customer');
    }
    return response.json();
  }

  async createCustomer(data: CreateCustomerRequest): Promise<Customer> {
    const response = await fetch(`${API_BASE_URL}/customers`, {
      method: 'POST',
      headers: this.getAuthHeaders(),
      body: JSON.stringify(data),
    });
    if (!response.ok) {
      if (response.status === 409) {
        throw new Error('Duplicate Customer - Customer number already exists');
      }
      const errorData = await response.json().catch(() => ({}));
      throw new Error(errorData.error || 'Failed to create customer');
    }
    return response.json();
  }

  async updateCustomer(customerNumber: string, data: UpdateCustomerRequest): Promise<Customer> {
    const response = await fetch(`${API_BASE_URL}/customers/${customerNumber}`, {
      method: 'PUT',
      headers: this.getAuthHeaders(),
      body: JSON.stringify(data),
    });
    if (!response.ok) {
      if (response.status === 404) {
        throw new Error('CUSTOMER NUMBER NOT FOUND');
      }
      const errorData = await response.json().catch(() => ({}));
      throw new Error(errorData.error || 'CUSTOMER UPDATE FAILED');
    }
    return response.json();
  }

  async deleteCustomer(customerNumber: string): Promise<void> {
    const response = await fetch(`${API_BASE_URL}/customers/${customerNumber}`, {
      method: 'DELETE',
      headers: this.getAuthHeaders(),
    });
    if (!response.ok) {
      if (response.status === 404) {
        throw new Error('CUSTOMER NUMBER NOT FOUND');
      }
      throw new Error('Failed to delete customer');
    }
  }

  async calculateCreditLimit(data: CalculateCreditLimitRequest): Promise<number> {
    const response = await fetch(
      `${API_BASE_URL}/customers/calculate-credit-limit?customerAge=${data.customerAge}&annualIncome=${data.annualIncome}&creditScore=${data.creditScore}`,
      {
        method: 'POST',
        headers: this.getAuthHeaders(),
      }
    );
    if (!response.ok) {
      throw new Error('Failed to calculate credit limit');
    }
    return response.json();
  }

  formatPhoneNumber(phone: string): string {
    const cleaned = phone.replace(/\D/g, '');
    
    if (cleaned.length === 10) {
      return `(${cleaned.slice(0, 3)}) ${cleaned.slice(3, 6)}-${cleaned.slice(6)}`;
    } else if (cleaned.length === 11 && cleaned[0] === '1') {
      return `1 (${cleaned.slice(1, 4)}) ${cleaned.slice(4, 7)}-${cleaned.slice(7)}`;
    }
    
    return phone;
  }

  validateCustomerNumber(customerNumber: string): boolean {
    return /^\d{6}$/.test(customerNumber);
  }

  validatePhoneNumber(phone: string): boolean {
    const cleaned = phone.replace(/\D/g, '');
    return cleaned.length === 10 || (cleaned.length === 11 && cleaned[0] === '1');
  }

  validateCreditScore(score: number): boolean {
    return score >= 300 && score <= 850;
  }

  validateCreditLimit(limit: number): boolean {
    return limit >= 500 && limit <= 100000;
  }
}

export const customerService = new CustomerService();
