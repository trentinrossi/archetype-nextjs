'use client';

import React, { useState } from 'react';
import { useRouter } from 'next/navigation';
import { customerService } from '@/services/customerService';
import { CreateCustomerRequest } from '@/types/customer';
import { Input, Button } from '@/components/ui';

export default function CreateCustomerPage() {
  const router = useRouter();
  const [formData, setFormData] = useState<CreateCustomerRequest>({
    customerNumber: '',
    customerName: '',
    customerAddress: '',
    customerPhone: '',
    customerCreditLimit: undefined,
    customerAge: undefined,
    annualIncome: undefined,
    creditScore: undefined,
  });
  const [loading, setLoading] = useState(false);
  const [calculating, setCalculating] = useState(false);
  const [errors, setErrors] = useState<Record<string, string>>({});

  const validateForm = (): boolean => {
    const newErrors: Record<string, string> = {};

    if (!formData.customerNumber) {
      newErrors.customerNumber = 'Customer number is required';
    } else if (!customerService.validateCustomerNumber(formData.customerNumber)) {
      newErrors.customerNumber = 'CUSTOMER NUMBER IS INVALID - Must be exactly 6 numeric characters';
    }

    if (!formData.customerName.trim()) {
      newErrors.customerName = 'Customer name is required';
    }

    if (!formData.customerAddress.trim()) {
      newErrors.customerAddress = 'Customer address is required';
    }

    if (!formData.customerPhone) {
      newErrors.customerPhone = 'Phone number is required';
    } else if (!customerService.validatePhoneNumber(formData.customerPhone)) {
      newErrors.customerPhone = 'Phone number must contain valid digits (10 or 11 digits)';
    }

    if (formData.customerCreditLimit !== undefined) {
      if (!customerService.validateCreditLimit(formData.customerCreditLimit)) {
        newErrors.customerCreditLimit = 'Credit limit must be between $500 and $100,000';
      }
    }

    if (formData.customerAge !== undefined && formData.customerAge <= 0) {
      newErrors.customerAge = 'Customer age must be a valid positive number';
    }

    if (formData.annualIncome !== undefined && formData.annualIncome < 0) {
      newErrors.annualIncome = 'Annual income must be a valid non-negative amount';
    }

    if (formData.creditScore !== undefined && !customerService.validateCreditScore(formData.creditScore)) {
      newErrors.creditScore = 'Credit score must be between 300 and 850';
    }

    setErrors(newErrors);
    return Object.keys(newErrors).length === 0;
  };

  const handleCalculateCreditLimit = async () => {
    if (!formData.customerAge || !formData.annualIncome || !formData.creditScore) {
      alert('Please enter Age, Annual Income, and Credit Score to calculate credit limit');
      return;
    }

    if (formData.customerAge <= 0) {
      alert('Customer age must be a valid positive number');
      return;
    }

    if (formData.annualIncome < 0) {
      alert('Annual income must be a valid non-negative amount');
      return;
    }

    if (!customerService.validateCreditScore(formData.creditScore)) {
      alert('Credit score must be between 300 and 850');
      return;
    }

    try {
      setCalculating(true);
      const calculatedLimit = await customerService.calculateCreditLimit({
        customerAge: formData.customerAge,
        annualIncome: formData.annualIncome,
        creditScore: formData.creditScore,
      });
      setFormData({ ...formData, customerCreditLimit: calculatedLimit });
      setErrors({ ...errors, customerCreditLimit: '' });
    } catch (err) {
      alert('Failed to calculate credit limit');
      console.error(err);
    } finally {
      setCalculating(false);
    }
  };

  const handleSubmit = async (e: React.FormEvent) => {
    e.preventDefault();
    
    if (!validateForm()) {
      return;
    }

    try {
      setLoading(true);
      const formattedPhone = customerService.formatPhoneNumber(formData.customerPhone);
      const dataToSubmit = {
        ...formData,
        customerPhone: formattedPhone,
        customerName: formData.customerName.toUpperCase(),
      };
      
      await customerService.createCustomer(dataToSubmit);
      router.push('/customers');
    } catch (err) {
      alert(err instanceof Error ? err.message : 'Failed to create customer');
      console.error(err);
    } finally {
      setLoading(false);
    }
  };

  const canCalculateCreditLimit = formData.customerAge && formData.annualIncome && formData.creditScore;

  return (
    <div className="p-6 max-w-3xl mx-auto">
      <div className="flex justify-between items-center mb-6">
        <h1 className="text-2xl font-bold">Add New Customer</h1>
        <Button variant="secondary" onClick={() => router.push('/customers')}>
          Back to List
        </Button>
      </div>
      
      <div className="bg-white shadow rounded-lg p-6">
        <form onSubmit={handleSubmit} className="space-y-6">
          <div className="border-b pb-4">
            <h2 className="text-lg font-semibold mb-4">Customer Information</h2>
            
            <div className="grid grid-cols-1 md:grid-cols-2 gap-4">
              <Input
                label="Customer Number"
                value={formData.customerNumber}
                onChange={(e) => {
                  setFormData({ ...formData, customerNumber: e.target.value });
                  setErrors({ ...errors, customerNumber: '' });
                }}
                placeholder="6-digit number"
                maxLength={6}
                required
                error={errors.customerNumber}
              />
              
              <Input
                label="Customer Name"
                value={formData.customerName}
                onChange={(e) => {
                  setFormData({ ...formData, customerName: e.target.value });
                  setErrors({ ...errors, customerName: '' });
                }}
                placeholder="Full name"
                maxLength={30}
                required
                error={errors.customerName}
              />
            </div>
            
            <div className="mt-4">
              <Input
                label="Address"
                value={formData.customerAddress}
                onChange={(e) => {
                  setFormData({ ...formData, customerAddress: e.target.value });
                  setErrors({ ...errors, customerAddress: '' });
                }}
                placeholder="Street address, City, State, ZIP"
                maxLength={50}
                required
                error={errors.customerAddress}
              />
            </div>
            
            <div className="mt-4">
              <Input
                label="Phone Number"
                value={formData.customerPhone}
                onChange={(e) => {
                  setFormData({ ...formData, customerPhone: e.target.value });
                  setErrors({ ...errors, customerPhone: '' });
                }}
                placeholder="10 or 11 digits"
                required
                error={errors.customerPhone}
              />
            </div>
          </div>

          <div className="border-b pb-4">
            <h2 className="text-lg font-semibold mb-4">Credit Information</h2>
            
            <div className="grid grid-cols-1 md:grid-cols-3 gap-4">
              <Input
                label="Age"
                type="number"
                value={formData.customerAge || ''}
                onChange={(e) => {
                  setFormData({ ...formData, customerAge: e.target.value ? Number(e.target.value) : undefined });
                  setErrors({ ...errors, customerAge: '' });
                }}
                placeholder="Customer age"
                min={0}
                error={errors.customerAge}
              />
              
              <Input
                label="Annual Income"
                type="number"
                value={formData.annualIncome || ''}
                onChange={(e) => {
                  setFormData({ ...formData, annualIncome: e.target.value ? Number(e.target.value) : undefined });
                  setErrors({ ...errors, annualIncome: '' });
                }}
                placeholder="Annual income"
                min={0}
                step={0.01}
                error={errors.annualIncome}
              />
              
              <Input
                label="Credit Score"
                type="number"
                value={formData.creditScore || ''}
                onChange={(e) => {
                  setFormData({ ...formData, creditScore: e.target.value ? Number(e.target.value) : undefined });
                  setErrors({ ...errors, creditScore: '' });
                }}
                placeholder="300-850"
                min={300}
                max={850}
                error={errors.creditScore}
              />
            </div>

            <div className="mt-4 flex items-end gap-4">
              <div className="flex-1">
                <Input
                  label="Credit Limit"
                  type="number"
                  value={formData.customerCreditLimit || ''}
                  onChange={(e) => {
                    setFormData({ ...formData, customerCreditLimit: e.target.value ? Number(e.target.value) : undefined });
                    setErrors({ ...errors, customerCreditLimit: '' });
                  }}
                  placeholder="$500 - $100,000"
                  min={500}
                  max={100000}
                  step={0.01}
                  error={errors.customerCreditLimit}
                />
              </div>
              <Button
                type="button"
                variant="secondary"
                onClick={handleCalculateCreditLimit}
                disabled={!canCalculateCreditLimit || calculating}
              >
                {calculating ? 'Calculating...' : 'Calculate Credit Limit'}
              </Button>
            </div>
            
            {canCalculateCreditLimit && (
              <p className="mt-2 text-sm text-gray-600">
                Enter age, income, and credit score, then click "Calculate Credit Limit" to auto-calculate
              </p>
            )}
          </div>
          
          <div className="flex gap-4 pt-4">
            <Button type="submit" disabled={loading}>
              {loading ? 'Creating Customer...' : 'Add Customer'}
            </Button>
            <Button
              type="button"
              variant="secondary"
              onClick={() => router.push('/customers')}
            >
              Cancel
            </Button>
          </div>
        </form>
      </div>
    </div>
  );
}
