'use client';

import React, { useEffect, useState } from 'react';
import { useParams, useRouter } from 'next/navigation';
import { customerService } from '@/services/customerService';
import { Customer, UpdateCustomerRequest } from '@/types/customer';
import { Input, Button } from '@/components/ui';

export default function EditCustomerPage() {
  const params = useParams();
  const router = useRouter();
  const [originalData, setOriginalData] = useState<Customer | null>(null);
  const [formData, setFormData] = useState<UpdateCustomerRequest>({});
  const [loading, setLoading] = useState(true);
  const [saving, setSaving] = useState(false);
  const [errors, setErrors] = useState<Record<string, string>>({});
  const [hasChanges, setHasChanges] = useState(false);

  useEffect(() => {
    if (params.customerNumber) {
      fetchCustomer(params.customerNumber as string);
    }
  }, [params.customerNumber]);

  useEffect(() => {
    if (originalData) {
      const changed = 
        formData.customerName !== originalData.customerName ||
        formData.customerAddress !== originalData.customerAddress ||
        formData.customerPhone !== originalData.customerPhone ||
        formData.customerCreditLimit !== originalData.customerCreditLimit ||
        formData.customerAge !== originalData.customerAge ||
        formData.annualIncome !== originalData.annualIncome ||
        formData.creditScore !== originalData.creditScore;
      setHasChanges(changed);
    }
  }, [formData, originalData]);

  const fetchCustomer = async (customerNumber: string) => {
    try {
      const data = await customerService.getCustomerByNumber(customerNumber);
      setOriginalData(data);
      setFormData({
        customerName: data.customerName,
        customerAddress: data.customerAddress,
        customerPhone: data.customerPhone,
        customerCreditLimit: data.customerCreditLimit,
        customerAge: data.customerAge,
        annualIncome: data.annualIncome,
        creditScore: data.creditScore,
      });
    } catch (err) {
      alert(err instanceof Error ? err.message : 'Failed to load customer');
      router.push('/customers');
    } finally {
      setLoading(false);
    }
  };

  const validateForm = (): boolean => {
    const newErrors: Record<string, string> = {};

    if (!formData.customerName?.trim()) {
      newErrors.customerName = 'Customer name is required';
    }

    if (!formData.customerAddress?.trim()) {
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

  const handleSubmit = async (e: React.FormEvent) => {
    e.preventDefault();
    
    if (!hasChanges) {
      alert('No changes detected');
      return;
    }

    if (!validateForm()) {
      return;
    }

    try {
      setSaving(true);
      const formattedPhone = customerService.formatPhoneNumber(formData.customerPhone || '');
      const dataToSubmit: UpdateCustomerRequest = {
        ...formData,
        customerPhone: formattedPhone,
        customerName: formData.customerName?.toUpperCase(),
      };
      
      await customerService.updateCustomer(params.customerNumber as string, dataToSubmit);
      router.push(`/customers/${params.customerNumber}`);
    } catch (err) {
      alert(err instanceof Error ? err.message : 'CUSTOMER UPDATE FAILED');
      console.error(err);
    } finally {
      setSaving(false);
    }
  };

  const handleReset = () => {
    if (originalData) {
      setFormData({
        customerName: originalData.customerName,
        customerAddress: originalData.customerAddress,
        customerPhone: originalData.customerPhone,
        customerCreditLimit: originalData.customerCreditLimit,
        customerAge: originalData.customerAge,
        annualIncome: originalData.annualIncome,
        creditScore: originalData.creditScore,
      });
      setErrors({});
    }
  };

  if (loading) return <div className="p-6">Loading customer data...</div>;
  if (!originalData) return <div className="p-6">Customer not found</div>;

  return (
    <div className="p-6 max-w-3xl mx-auto">
      <div className="flex justify-between items-center mb-6">
        <div>
          <h1 className="text-2xl font-bold">Update Customer</h1>
          <p className="text-gray-600 mt-1">Customer Number: {originalData.customerNumber}</p>
        </div>
        <Button variant="secondary" onClick={() => router.push(`/customers/${params.customerNumber}`)}>
          Back to Details
        </Button>
      </div>
      
      <div className="bg-white shadow rounded-lg p-6">
        <form onSubmit={handleSubmit} className="space-y-6">
          <div className="border-b pb-4">
            <h2 className="text-lg font-semibold mb-4">Customer Information</h2>
            
            <div className="grid grid-cols-1 gap-4">
              <Input
                label="Customer Name"
                value={formData.customerName || ''}
                onChange={(e) => {
                  setFormData({ ...formData, customerName: e.target.value });
                  setErrors({ ...errors, customerName: '' });
                }}
                placeholder="Full name"
                maxLength={30}
                required
                error={errors.customerName}
              />
              
              <Input
                label="Address"
                value={formData.customerAddress || ''}
                onChange={(e) => {
                  setFormData({ ...formData, customerAddress: e.target.value });
                  setErrors({ ...errors, customerAddress: '' });
                }}
                placeholder="Street address, City, State, ZIP"
                maxLength={50}
                required
                error={errors.customerAddress}
              />
              
              <Input
                label="Phone Number"
                value={formData.customerPhone || ''}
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
            
            <div className="grid grid-cols-1 md:grid-cols-2 gap-4">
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
                required
                error={errors.customerCreditLimit}
              />
              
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
          </div>

          {hasChanges && (
            <div className="bg-yellow-50 border border-yellow-200 rounded p-3 text-yellow-800">
              You have unsaved changes
            </div>
          )}
          
          <div className="flex gap-4 pt-4">
            <Button type="submit" disabled={saving || !hasChanges}>
              {saving ? 'Saving Changes...' : 'Update Customer'}
            </Button>
            <Button
              type="button"
              variant="secondary"
              onClick={handleReset}
              disabled={!hasChanges}
            >
              Reset Changes
            </Button>
            <Button
              type="button"
              variant="secondary"
              onClick={() => router.push(`/customers/${params.customerNumber}`)}
            >
              Cancel
            </Button>
          </div>
        </form>
      </div>
    </div>
  );
}
